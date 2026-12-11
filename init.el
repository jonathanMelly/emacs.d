;;; Bootstrap
;; Clear git worktree env vars that may pollute child processes...
(setenv "GIT_INDEX_FILE" nil)
(setenv "GIT_DIR" nil)       ; also good to clear these two
(setenv "GIT_WORK_TREE" nil)

;; Elpaca package manager — must come first in init.el
;;
;; The block below up to `(elpaca `(,@elpaca-order))' is Elpaca's stock
;; installer, copied verbatim (no local changes). It is versioned: Elpaca
;; warns "installer version does not match N" at startup when it is outdated
;; (after a package update brought a new Elpaca; 0.12 renamed repos/ to
;; sources/ and broke it). To upgrade it:
;;   1. Close Emacs.
;;   2. Open elpaca/sources/elpaca/doc/installer.el (or the README "Installer"
;;      section) and copy its block over the one below, replacing it entirely.
;;   3. If the release notes say a directory was renamed, rename it in
;;      elpaca/ (e.g. repos -> sources) and delete elpaca/builds/ (symlinks
;;      into the old path dangle; Elpaca rebuilds them at next start).
;;   4. Start Emacs, then check the `C' key (versions) in `elpaca-manager':
;;      `my/elpaca-refresh-versions' uses Elpaca internals that get renamed.
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Uncomment to pin versions via lock file:
;; (setq elpaca-lock-file (expand-file-name "elpaca.lock" user-emacs-directory))

(elpaca elpaca-use-package
  (elpaca-use-package-mode))

;; compat ships (older) with Emacs 30, so elpaca treats it as built-in and
;; never installs it; magit/transient/vertico/consult... now need >= 31.
;; Declaring it explicitly makes elpaca build it from GNU ELPA.
(elpaca compat)

;; New magit/transient dependency (tarsius/cond-let, on MELPA). Must be queued
;; before them so elpaca can resolve its repo dir.
(elpaca cond-let)


;;; System
;; Encoding — set early before packages load
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)

(defconst my/file-watches-lock-dirs (eq system-type 'windows-nt)
  "Non-nil where a file watch locks its directory: a w32notify watch keeps a
handle open, so Explorer cannot delete or rename it nor its parents.
There, treemacs and eglot get no watches (they watch whole trees, buffer or
not). Auto-revert keeps its one watch per file buffer: kill the buffer to
free the folder.")

;; Auto-revert on OS file events. Emacs polls every 5s by default even with
;; watches (they can miss events); this stops the timer whenever every
;; auto-revert buffer has a watch: it only ticks once after a file is opened
;; (that tick adds the watch) and while an unwatchable file (UNC path,
;; failed watch) stays open. Focus-in also checks, see `my/on-focus-change'.
(setq auto-revert-avoid-polling t)
(global-auto-revert-mode 1)

;; Autosave when Emacs loses focus (e.g. switching to browser for testing)
(defun my/autosave-safe-p ()
  "Non-nil if saving the current buffer cannot prompt or undo a deletion.
`verify-visited-file-modtime' is nil for a file deleted or changed on disk,
and t for a new file never saved."
  (and buffer-file-name
       (buffer-modified-p)
       (not buffer-read-only)
       (not (string-match-p "^[ *]" (buffer-name)))
       (file-directory-p (file-name-directory buffer-file-name))
       (verify-visited-file-modtime)))

(defun my/autosave-buffer ()
  (when (my/autosave-safe-p)
    (save-buffer)))

;; Treemacs has no file watches (see ;;; Treemacs): catch up with external
;; changes when Emacs gets the focus back.
(defun my/treemacs-refresh-visible ()
  (when-let* (((featurep 'treemacs))
              (window (treemacs-get-local-window)))
    ;; Writable: marking a deleted project root unreadable edits the buffer.
    (with-current-buffer (window-buffer window)
      (let ((inhibit-read-only t))
        (treemacs--do-refresh (current-buffer) 'all)))))

(defun my/on-focus-change ()
  (my/autosave-buffer)
  (when (frame-focus-state)
    (when my/file-watches-lock-dirs
      (when (fboundp 'my/filewatch-sweep) ; not defined if init aborted early
        (my/filewatch-sweep))            ; resume from standby, see ;;; File watches
      (my/treemacs-refresh-visible))
    (auto-revert-buffers)))            ; revert unwatched buffers, re-add swept watches

(when (>= emacs-major-version 27)
  (setq after-focus-change-function #'my/on-focus-change))

;; Windows-specific system settings
(when (eq system-type 'windows-nt)
  (setq find-program "gfind")  ;; use scoop unix tools shim
  ;; default emacs restart doesn't work on Windows for non-daemon
  (use-package restart-emacs :ensure t)
  ;; Increase pipe buffers for LSP/process communication
  (setq w32-pipe-buffer-size (* 64 1024))
  (setq w32-pipe-read-delay 0)
  ;; Higher evaluation limits
  (setq max-specpdl-size 10000)
  (setq max-lisp-eval-depth 10000))

;; macOS-specific settings
(when (eq system-type 'darwin)
  (setq mac-right-option-modifier nil)
  (global-set-key (kbd "<home>") 'move-beginning-of-line)
  (global-set-key (kbd "<end>") 'move-end-of-line))


;;; Git
;; Git\cmd\git.exe is a wrapper that starts a second git.exe: every git
;; call from vc/Magit pays two process creations instead of one. Process
;; creation is the dominant cost on Windows (measured 2026-09: ~60ms each;
;; it was ~300ms while the Impero client injected ImperoInj64.dll into
;; every process, until its services were disabled on this PC).
;; scoop's "current" junction survives git updates (no version in path).
(defvar my/git-exe "c:/ws/apps/scoop/apps/git/current/mingw64/bin/git.exe"
  "Real git binary, bypassing the cmd\\git.exe wrapper.")
(when (file-executable-p my/git-exe)
  (setq vc-git-program my/git-exe))

;; Load transient early — magit requires a newer version than bundled
(use-package transient :ensure (:wait t))
(use-package with-editor :ensure t)

(use-package magit
  :ensure t
  :after with-editor
  :config
  (setq magit-define-global-key-bindings "recommended")
  ;; Bypass the Git Bash wrapper executable entirely (see my/git-exe above)
  (when (file-executable-p my/git-exe)
    (setq magit-git-executable my/git-exe))

  ;; One Magit refresh cache for the whole status command: Magit's own
  ;; per-refresh cache didn't cover setup, which ran the same
  ;; `rev-parse --show-toplevel' 4 times (status: 13 git calls -> 10).
  ;; Same answers, only duplicates removed. `magit--refresh-cache' is
  ;; internal: if Magit renames it, this binds an unused variable and
  ;; silently does nothing, it cannot break anything.
  ;; (Other tweaks tried 2026-09 were dropped once process creation got
  ;; cheap: stash via .git/logs/refs/stash breaks with reftable, gitdir/
  ;; bare caches could go stale, skipping update-index / reading the
  ;; untracked setting diverged from Magit, for ~0.1-0.2s total.)
  (defun my/magit-share-refresh-cache (orig &rest args)
    (let ((magit--refresh-cache (or magit--refresh-cache (list (cons 0 0)))))
      (apply orig args)))
  (advice-add 'magit-status-setup-buffer :around #'my/magit-share-refresh-cache)


  ;; Get the default full hook list from magit's standard-value
  (defvar magit-full-status-sections-hook
    (eval (car (get 'magit-status-sections-hook 'standard-value)))
    "Full magit status sections hook (magit's default).")

  ;; Hooks to remove for fast mode
  (defvar magit-removed-hooks-for-fast
    '(magit-insert-status-headers
      magit-insert-unpushed-to-pushremote
      magit-insert-unpushed-to-upstream-or-recent
      magit-insert-unpulled-from-pushremote
      magit-insert-unpulled-from-upstream)
    "Hooks removed in fast mode.")

  ;; Create fast mode hook list by filtering
  (defvar magit-fast-status-sections-hook
    (seq-filter (lambda (hook)
                  (not (memq hook magit-removed-hooks-for-fast)))
                magit-full-status-sections-hook)
    "Fast magit status sections hook (without headers and push/pull info).")

  ;; Start in fast mode
  (setq magit-status-sections-hook magit-fast-status-sections-hook)
  (setq magit-commit-show-diff nil)

  ;; Toggle between fast and full status
  (defun magit-toggle-fast-status-and-refresh ()
    "Toggle between fast and full magit status, then refresh."
    (interactive)
    (if (memq 'magit-insert-status-headers magit-status-sections-hook)
        (progn
          (setq magit-status-sections-hook magit-fast-status-sections-hook)
          (setq magit-commit-show-diff nil)
          (message "Magit fast status enabled"))
      (progn
        (setq magit-status-sections-hook magit-full-status-sections-hook)
        (setq magit-commit-show-diff t)
        (message "Magit full status enabled")))
    (magit-refresh))

  (with-eval-after-load 'magit
    (define-key magit-status-mode-map (kbd "a") #'magit-toggle-fast-status-and-refresh))

  :bind
  (("C-x g" . magit-status)
   ("C-c g" . magit-dispatch)
   ("C-c f" . magit-file-dispatch)))

;; Delta diff viewer (only activates when delta executable is found)
(use-package magit-delta
  :ensure t
  :after magit
  :init
  (when (executable-find "delta")
    (add-hook 'magit-mode-hook 'magit-delta-mode)))

;; magit-todos: scan for TODO/FIXME in project — off by default (toggle with magit-todos-mode)
(defun my/magit-todos--sort-by-number (a b)
  "Sort todos by number prefix in the item text."
  (let* ((desc-a (magit-todos-item-description a))
         (desc-b (magit-todos-item-description b))
         (num-a (when (string-match "^\\([0-9]+\\)" desc-a)
                  (string-to-number (match-string 1 desc-a))))
         (num-b (when (string-match "^\\([0-9]+\\)" desc-b)
                  (string-to-number (match-string 1 desc-b)))))
    (cond
     ((and num-a num-b) (< num-a num-b))
     (num-a t)
     (num-b nil)
     (t (string< desc-a desc-b)))))

;; hl-todo: highlight TODO/FIXME keywords — declared here as magit-todos depends on it
(use-package hl-todo
  :ensure t
  :config
  (add-hook 'flymake-mode-hook
            (lambda ()
              (hl-todo-mode 1)
              (add-hook 'flymake-diagnostic-functions #'hl-todo-flymake nil t))))

(use-package magit-todos
  :ensure t
  :after (magit hl-todo)
  :config
  ;; (magit-todos-mode 1)  ;; opt-in — enable manually or per project
  (when (eq system-type 'windows-nt)
    ;; rg scanner has issues on Windows: https://github.com/alphapapa/magit-todos/issues/29
    (setq magit-todos-nice nil)
    (setq magit-todos-scanner 'magit-todos--scan-with-git-grep))
  (setq magit-todos-sort-order '(my/magit-todos--sort-by-number
                                 magit-todos--sort-by-filename
                                 magit-todos--sort-by-position))
  (setq magit-todos-scan-untracked t))

;; Add --name-status to git log output
(setq vc-git-log-switches '("--name-status"))


;;; UI
;; neomacs's load-theme doesn't rebind load-path to custom-theme-load-path
;; while loading a theme file (unlike stock GNU Emacs), so the modus themes'
;; internal (require 'modus-themes) fails to find the sibling file in
;; etc/themes/. Add it to load-path ourselves as a workaround.
(when (boundp 'invocation-directory)
  (add-to-list 'load-path (expand-file-name "etc/themes" invocation-directory)))
(load-theme 'modus-vivendi-tritanopia t)

;; Hack font as default
(customize-set-variable 'default-frame-alist
                        '((font . "Hack-12")))

;; Symbols (for mood-line) and emojis
;; Install Noto Emoji (https://fonts.google.com/noto/specimen/Noto+Emoji) for emoji support
(set-fontset-font
 t 'symbol (font-spec :family "Segoe UI Symbol") nil 'append)

;; Minimal UI
(menu-bar-mode -1)
(tool-bar-mode -1)
(pixel-scroll-precision-mode 1)

(setq show-trailing-whitespace t)
(setq delete-by-moving-to-trash t)
(electric-pair-mode 1)
;; Backticks cause issues in some modes — keep electric-quote simple
(setq electric-quote-chars '(?\" ?\" ?\' ?\' ?\' ?\'))
(electric-quote-mode 1)
(setq mouse-drag-copy-region t)

;; Resizable window dividers (drag with mouse)
(window-divider-mode 1)

;; Outline folding in all text and code buffers
(add-hook 'text-mode-hook 'outline-minor-mode)
(add-hook 'prog-mode-hook 'outline-minor-mode)

(defun show-all-universal ()
  (interactive)
  (if (derived-mode-p 'org-mode) (org-show-all) (outline-show-all)))

(defun hide-levels-universal (n)
  (interactive "p")
  (if (derived-mode-p 'org-mode) (org-content n) (outline-hide-sublevels n)))


;;; Modeline
;; https://gitlab.com/jessieh/mood-line
(use-package mood-line
  :ensure t
  :demand t
  :config
  (mood-line-mode)
  (setq mood-line-format
        '(((or (mood-line-segment-buffer-status) (mood-line-segment-client) " ")
           " " (mood-line-segment-project) "/"
           (mood-line-segment-buffer-name) " " (mood-line-segment-anzu) " "
           (mood-line-segment-cursor-position) ""
           #(":" 0 1 (face mood-line-unimportant))
           (mood-line-segment-cursor-point) " " (mood-line-segment-region)
           " " (mood-line-segment-scroll) "")
          (" " (mood-line-segment-encoding) "/" (mood-line-segment-eol) " "
           " " (mood-line-segment-vc) "  "
           (mood-line-segment-major-mode) " " (mood-line-segment-misc-info)
           "  " (mood-line-segment-checker) "  " (mood-line-segment-process)
           " "))))

;; Anzu: show match count during isearch
(use-package anzu
  :ensure t
  :config
  (global-anzu-mode 1))

;; neomacs on Windows: select-frame-set-input-focus doesn't reliably raise
;; OS input focus to the target frame (same issue worked around below in
;; my/emacs-frame). Advise it globally so other-frame (C-x 5 o), C-x f
;; (my/consult-frame), consult-buffer-other-frame, etc. all grab focus.
;; (when (eq system-type 'windows-nt)
;;   (advice-add 'select-frame-set-input-focus :around
;;               (lambda (orig frame &rest args)
;;                 (raise-frame frame)
;;                 (if (fboundp 'w32-focus-frame)
;;                     (w32-focus-frame frame)
;;                   (apply orig frame args))
;;                 (select-frame frame))))

;; we kanata hook
(when (eq system-type 'windows-nt)

  (defun my/kanata-first-again (&optional _frame)
    "Restart Kanata when the first GUI frame appears."
    (when (= 1 (seq-count #'display-graphic-p (frame-list)))
      (call-process "wew" nil 0 nil "restart")))

  ;; daemon / emacsclient -c
  (add-hook 'after-make-frame-functions #'my/kanata-first-again)

  ;; standalone emacs
  (add-hook 'window-setup-hook #'my/kanata-first-again))

;;; Frames & Windows
(winner-mode 1)

(defun consult-winner-history ()
  "Browse and restore winner-mode history with live preview.
Navigate through window configuration history with instant preview."
  (interactive)
  (require 'winner)
  (require 'consult)
  (unless winner-mode
    (user-error "Winner mode is not enabled. Run M-x winner-mode first"))
  (let* ((original-config (current-window-configuration))
         (ring (winner-ring (selected-frame)))
         (ring-length (if ring (ring-length ring) 0))
         (candidates '()))
    (unless (and ring (> ring-length 0))
      (user-error "No winner history available"))
    (dotimes (i ring-length)
      (let* ((entry (ring-ref ring i))
             (config (if (consp entry) (car entry) entry))
             (windows-info '())
             (window-count 0))
        (when (window-configuration-p config)
          (save-window-excursion
            (set-window-configuration config)
            (walk-windows
             (lambda (win)
               (setq window-count (1+ window-count))
               (let* ((buf (window-buffer win))
                      (buf-name (buffer-name buf))
                      (buf-file (buffer-file-name buf)))
                 (push (if buf-file
                           (file-name-nondirectory buf-file)
                         buf-name)
                       windows-info)))
             nil t))
          (let ((desc (format "%2d window%s | %s [-%d]"
                              window-count
                              (if (= window-count 1) "" "s")
                              (string-join (reverse windows-info) ", ")
                              (1+ i))))
            (push (cons desc config) candidates)))))
    (unless candidates
      (user-error "No valid window configurations in history"))
    (set-window-configuration original-config)
    (condition-case nil
        (let* ((selected
                (consult--read
                 (nreverse candidates)
                 :prompt "Winner history: "
                 :lookup #'consult--lookup-cdr
                 :preview-key 'any
                 :require-match t
                 :sort nil
                 :state (lambda (action cand)
                          (pcase action
                            ('preview
                             (when cand
                               (let ((config (cdr (assoc cand candidates))))
                                 (when (window-configuration-p config)
                                   (set-window-configuration config)))))
                            ('return
                             (set-window-configuration original-config)))))))
          (when selected
            (set-window-configuration selected)
            (message "Restored window configuration")))
      (quit
       (set-window-configuration original-config)
       (message "Cancelled - restored original configuration")))))

(defun my/consult-frame ()
  "Select a frame using consult, only showing graphical frames."
  (interactive)
  (let* ((frames (seq-filter (lambda (f) (display-graphic-p f)) (frame-list)))
         (frame-alist (mapcar (lambda (f)
                                (cons (frame-parameter f 'name) f))
                              frames))
         (selected (completing-read "Frame: " frame-alist nil t)))
    (when selected
      (select-frame-set-input-focus (cdr (assoc selected frame-alist))))))

(defun my/make-frame-command ()
  "Create a new frame, prompting for its name."
  (interactive)
  (let* ((name (read-string "Frame name (empty for auto): "))
         (params (if (string-empty-p name)
                     nil
                   `((name . ,name)))))
    (make-frame params)))

(global-set-key (kbd "C-x 5 2") 'my/make-frame-command)
(global-unset-key (kbd "C-x f"))
(global-set-key (kbd "C-x F") 'set-fill-column)
(global-set-key (kbd "C-x f") 'my/consult-frame)


;;; Keybindings
(global-set-key (kbd "<f3>") 'ace-window)
(global-set-key (kbd "M-o") 'other-window)
(global-set-key (kbd "S-<f4>") 'kill-buffer)
(global-set-key (kbd "S-<f5>") 'diff-buffer-with-file)
(global-set-key (kbd "S-<f11>") 'toggle-frame-fullscreen)  ;; f11 is @ on bépo

(global-set-key (kbd "C-c a") 'org-agenda)
(global-set-key (kbd "C-c c") 'org-capture)
(global-set-key (kbd "C-c l") 'org-toggle-link-display)
(global-set-key (kbd "C-c j v") 'visual-line-mode)

;; Outline level bindings (works in org and other outline modes)
(global-set-key (kbd "C-c 0") 'show-all-universal)
(global-set-key (kbd "C-c 1") (lambda () (interactive) (hide-levels-universal 1)))
(global-set-key (kbd "C-c 2") (lambda () (interactive) (hide-levels-universal 2)))
(global-set-key (kbd "C-c 3") (lambda () (interactive) (hide-levels-universal 3)))
(global-set-key (kbd "C-c 4") (lambda () (interactive) (hide-levels-universal 4)))


;; Bépo+kana layout: f5-f12 mapped to bracket/symbol characters
;; vkoem8 "kana" key doesn't work with modifier keys, so we remap here
;; not anymore needed thanks to kanata and we

;; Undo-redo — avoids M-_ issues with kana altgr layout
;(keymap-global-set "C-!" 'undo-redo)

;(define-key key-translation-map [f5] (kbd "["))
;(global-set-key (kbd "C-<f5>") (key-binding (kbd "C-[")))
;(global-set-key (kbd "M-<f5>") (key-binding (kbd "M-[")))
;(global-set-key (kbd "C-M-<f5>") (key-binding (kbd "C-M-[")))

;(define-key key-translation-map [f6] (kbd "]"))
;(global-set-key (kbd "C-<f6>") (key-binding (kbd "C-]")))
;(global-set-key (kbd "M-<f6>") (key-binding (kbd "M-]")))
;(global-set-key (kbd "C-M-<f6>") (key-binding (kbd "C-M-]")))

;(define-key key-translation-map [f7] (kbd "{"))
;; (global-set-key (kbd "C-<f7>") (key-binding (kbd "C-}")))
;; (global-set-key (kbd "M-<f7>") (key-binding (kbd "M-}")))
;; (global-set-key (kbd "C-M-<f7>") (key-binding (kbd "C-M-}")))

;; (define-key key-translation-map [f8] (kbd "}"))
;; (global-set-key (kbd "C-<f8>") (key-binding (kbd "C-}")))
;; (global-set-key (kbd "M-<f8>") (key-binding (kbd "M-}")))
;; (global-set-key (kbd "C-M-<f8>") (key-binding (kbd "C-M-}")))

;; (define-key key-translation-map [f9] (kbd "<"))
;; (global-set-key (kbd "C-<f9>") (key-binding (kbd "C-<")))
;; (global-set-key (kbd "M-<f9>") (key-binding (kbd "M-<")))
;; (global-set-key (kbd "C-M-<f9>") (key-binding (kbd "C-M-<")))

;; (define-key key-translation-map [f10] (kbd ">"))
;; (global-set-key (kbd "C-<f10>") (key-binding (kbd "C->")))
;; (global-set-key (kbd "M-<f10>") (key-binding (kbd "M->")))
;; (global-set-key (kbd "C-M-<f10>") (key-binding (kbd "C-M->")))

;; (define-key key-translation-map [f11] (kbd "@"))
;; (global-set-key (kbd "C-<f11>") (key-binding (kbd "C-@")))
;; (global-set-key (kbd "M-<f11>") (key-binding (kbd "M-@")))
;; (global-set-key (kbd "C-M-<f11>") (key-binding (kbd "C-M-@")))

;; (define-key key-translation-map [f12] (kbd "%"))
;; (global-set-key (kbd "C-<f12>") (key-binding (kbd "C-%")))
;; (global-set-key (kbd "M-<f12>") (key-binding (kbd "M-%")))
;; (global-set-key (kbd "C-M-<f12>") (key-binding (kbd "C-M-%")))

;; Open Total Commander at current buffer's location (or default-directory)
(defun my/open-totalcmd-here ()
  "Open Total Commander at current buffer's file location or default-directory."
  (interactive)
  (my/open-with-totalcmd (or (buffer-file-name) default-directory)))

(global-set-key (kbd "C-c t") #'my/open-totalcmd-here)

;; Copy buffer path: default = relative to project, C-u = full absolute path
(defun my/copy-buffer-path (arg)
  "Copy current buffer's file path to kill ring.
Without prefix: relative to project root (or full path if no project).
With C-u: full absolute path."
  (interactive "P")
  (if-let ((file (buffer-file-name)))
      (let* ((full (expand-file-name file))
             (path (if arg
                       full
                     (if-let ((proj (project-current)))
                         (file-relative-name full (project-root proj))
                       full))))
        (kill-new path)
        (message "Copied: %s" path))
    (user-error "Buffer has no file")))

(global-set-key (kbd "C-c p") #'my/copy-buffer-path)

(defun my/open-terminal-here ()
  "Open configured terminal in current buffer's directory."
  (interactive)
  (let* ((dir (expand-file-name
               (if (buffer-file-name)
                   (file-name-directory (buffer-file-name))
                 default-directory)))
         (default-directory dir))
    (start-process "terminal" nil "console")))

;; Windows Terminal (quake window) here
(global-set-key (kbd "C-c x") #'my/open-terminal-here)

;; lazygit in external terminal
(global-set-key (kbd "C-c z") #'my/lazygit)


;;; Completion
;; https://github.com/minad/vertico
(use-package vertico :ensure (:wait t :files (:defaults "extensions/*"))
  :init
  (setq vertico-count 20)
  (setq vertico-resize t)
  (setq vertico-cycle t)
  (vertico-mode)
  (vertico-multiform-mode 1)
  :config
  (add-to-list 'vertico-multiform-categories '(embark-keybinding grid))
  (define-key vertico-map (kbd "C-o") #'toggle-orderless-in-minibuffer))

;; Toggle orderless on/off during active minibuffer completion
(defun toggle-orderless-in-minibuffer ()
  "Toggle orderless completion style in current minibuffer session."
  (interactive)
  (when (minibufferp)
    (let* ((contents (minibuffer-contents-no-properties))
           (point-pos (- (point) (minibuffer-prompt-end))))
      (if (memq 'orderless completion-styles)
          (progn
            (setq-local completion-styles '(basic partial-completion emacs22))
            (minibuffer-message " [Orderless OFF]"))
        (setq-local completion-styles '(orderless basic))
        (minibuffer-message " [Orderless ON]"))
      (delete-minibuffer-contents)
      (insert contents)
      (goto-char (+ (minibuffer-prompt-end) (max 0 point-pos)))
      (when (and (boundp 'vertico--input) (fboundp 'vertico--update))
        (setq vertico--input nil)
        (vertico--update)))))

;; https://github.com/minad/consult
;; DOC: ~/.emacs.d/elpaca/sources/consult/README.org
(use-package consult :ensure t
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h"   . consult-history)
         ("C-c k"   . consult-kmacro)
         ("C-c m"   . consult-man)
         ("C-c i"   . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings
         ("C-x M-:" . consult-complex-command)
         ("C-x b"   . consult-buffer)
         ("C-x 4 b" . consult-buffer-other-window)
         ("C-x 5 b" . consult-buffer-other-frame)
         ("C-x t b" . consult-buffer-other-tab)
         ("C-x r b" . consult-bookmark)
         ("C-x p b" . consult-project-buffer)
         ;; Register access
         ("M-#"   . consult-register-load)
         ("M-'"   . consult-register-store)
         ("C-M-#" . consult-register)
         ;; Other
         ("M-y" . consult-yank-pop)
         ;; M-g goto bindings
         ("M-g e"   . consult-compile-error)
         ("M-g f"   . consult-flymake)
         ("M-g g"   . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("M-g o"   . consult-outline)
         ("M-g m"   . consult-mark)
         ("M-g k"   . consult-global-mark)
         ("M-g i"   . consult-imenu)
         ("M-g I"   . consult-imenu-multi)
         ("M-g w"   . consult-winner-history)
         ;; M-s search bindings  (lowercase = project, uppercase = workspace)
         ("M-s f" . consult-fd)
         ("M-s F" . my/treemacs-workspace-find-file) ; workspace scope (also C-x t f)
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s R" . rg-menu)                         ; transient: includes workspace via "w"
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ("M-s s" . consult-eglot-symbols)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e"   . consult-isearch-history)
         ("M-s e" . consult-isearch-history)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)
         ("M-r" . consult-history))
  :init
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  (setq consult-narrow-key "C-+")
  ;; Use consult for in-region completion
  (setq completion-in-region-function #'consult-completion-in-region)
  ;; TAB: indent first, then complete
  (setq tab-always-indent 'complete)
  (advice-add 'complete-symbol :override #'completion-at-point)
  ;; Modified (unsaved) buffers source
  (setq consult--source-modified-buffer
        `(:name "Modified"
          :narrow ?M
          :category buffer
          :state consult--buffer-state
          :items ,(lambda ()
                    (mapcar #'buffer-name
                            (seq-filter
                             (lambda (buf)
                               (and (buffer-modified-p buf)
                                    (buffer-file-name buf)))
                             (buffer-list))))))
  (add-to-list 'consult-buffer-sources 'consult--source-modified-buffer)
  ;; ripgrep args (rg sometimes crashes/blocks on Windows without these)
  (setq consult-ripgrep-args
        "rg -. --no-ignore-files --null --line-buffered --color=never --max-columns=1000 --path-separator / --smart-case --no-heading --line-number -M 500")
  :hook (completion-list-mode . consult-preview-at-point-mode))

;; Orderless: space-separated pattern matching
(use-package orderless :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (orderless-matching-styles '(orderless-literal orderless-regexp orderless-flex orderless-initialism))
  (orderless-smart-case t))

;; Case-insensitive completion (also helps eglot)
(setq completion-ignore-case t)

;; Marginalia: rich annotations in minibuffer
(use-package marginalia :ensure t
  :init
  (marginalia-mode))

;; Embark: contextual actions on minibuffer candidates
(use-package embark :ensure t
  :bind
  (("C-."   . embark-act)
   ("M-."   . embark-dwim)
   ("C-h B" . embark-bindings))
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult :ensure t
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; Embark: open files/org-links with Total Commander
(with-eval-after-load 'embark
  (defun my/embark-open-org-link-with-tc (link)
    "Open org LINK with Total Commander."
    (let ((path (if (string-prefix-p "file:" link)
                    (substring link 5)
                  link)))
      (my/open-with-totalcmd path)))
  (define-key embark-file-map (kbd "T") #'my/open-with-totalcmd)
  (with-eval-after-load 'org
    (define-key embark-org-link-map (kbd "T") #'my/embark-open-org-link-with-tc)))

;; Savehist: persist minibuffer history across sessions
(use-package savehist
  :init
  (savehist-mode))

;; Emacs built-in minibuffer configuration
(use-package emacs
  :custom
  (enable-recursive-minibuffers t)
  (read-extended-command-predicate #'command-completion-default-include-p)
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt)))

;; Denote integration with consult
(use-package consult-denote
  :ensure t
  :bind
  (("C-c n f" . consult-denote-find)
   ("C-c n g" . consult-denote-grep))
  :config
  (consult-denote-mode 1))


;;; Search / find
;; ripgrep integration with custom type aliases and treemacs workspace support
(use-package rg :ensure t
  :config
  (setq rg-custom-type-aliases
        (append rg-custom-type-aliases
                '(("denoteExts" . "*.md *.txt *.org"))))
  (rg-define-search rg-org
    :dir "~/org"
    :files "denoteExts"
    :format literal
    :flags ("--word-regexp")
    :menu ("Custom" "o" "Org"))
  ;; Use ripgrep for xref searches
  (setq xref-search-program 'ripgrep))

(setq consult-fd-args
      '("fd" "--type" "f" "--no-ignore" "--hidden" "--color" "never"))

;;; Treemacs
;; Refresh treemacs VC state when checking in files
(defun my/treemacs-refresh-current-file ()
  "Refresh current file's VC state in treemacs."
  (when (and (treemacs-get-local-window) buffer-file-name)
    (treemacs-refresh-single-node buffer-file-name)))

(add-hook 'vc-checkin-hook #'my/treemacs-refresh-current-file)

;; Where watches lock folders, none for treemacs (the tree is refreshed on
;; focus instead, see `my/file-watches-lock-dirs').
;; Turning `treemacs-filewatch-mode' off only drops existing watches: treemacs
;; adds new ones regardless, from inlined code that advice cannot reach.
(defun my/treemacs-refuse-watch (orig file flags callback)
  (unless (eq callback 'treemacs--filewatch-callback)
    (funcall orig file flags callback)))
(when my/file-watches-lock-dirs
  (advice-add 'file-notify-add-watch :around #'my/treemacs-refuse-watch))

(use-package treemacs
  :ensure t
  :defer t
  :bind
  (:map global-map
        ("C-x t s"   . treemacs-select-window)
        ("C-x t 1"   . treemacs-delete-other-windows)
        ("C-x t t"   . treemacs)
        ("C-x t d"   . treemacs-select-directory)
        ("C-x t B"   . treemacs-bookmark)
        ("C-x t f"   . my/treemacs-workspace-find-file) ; alias for M-s F
        ("C-x t M-t" . treemacs-find-tag))
  :config
  ;; Performance settings for Windows
  (setq treemacs-file-event-delay      2000   ; ms to batch file events before refresh
        treemacs-silent-refresh        t
        treemacs-silent-filewatch      t
        treemacs-collapse-dirs         0       ; no single-child dir merging (extra stat calls)
        treemacs-is-never-other-window nil)
  (treemacs-follow-mode -1)           ; don't track current buffer in tree
  (treemacs-filewatch-mode (if my/file-watches-lock-dirs -1 1)) ; see `my/treemacs-refuse-watch'
  (treemacs-git-mode 'deferred)       ; renders from cache immediately, git update is async
  (define-key treemacs-mode-map (kbd "<right>") #'treemacs-TAB-action)
  (define-key treemacs-mode-map (kbd "<left>")  #'treemacs-TAB-action)

  (defun my/treemacs-workspace-find-file (&optional no-ignore)
    "Find file across all roots in current treemacs workspace.
With prefix arg (C-u), include gitignored files and vendor/node_modules.
Uses fd if available (fast, respects .gitignore), otherwise falls back to
directory-files-recursively with a skip-list for heavy dirs."
    (interactive "P")
    (if-let ((workspace (treemacs-current-workspace)))
        (let* ((projects  (treemacs-workspace->projects workspace))
               (roots     (mapcar #'treemacs-project->path projects))
               (fd-bin    (executable-find "fd"))
               (skip-dirs '("node_modules" "vendor" ".git" ".svn" ".hg"
                            "dist" "build" ".next" ".nuxt" "__pycache__"
                            "target" "obj" "bin" "out" ".cache" ".parcel-cache"
                            "coverage" ".turbo" ".angular"))
               (dir-pred  (lambda (dir)
                            (not (member (file-name-nondirectory dir) skip-dirs))))
               (files
                (apply #'append
                       (mapcar (lambda (root)
                                 (if fd-bin
                                     (apply #'process-lines
                                            fd-bin "--type" "f"
                                            "--color" "never"
                                            "--absolute-path"
                                            (append (when no-ignore '("--no-ignore"))
                                                    (list "." root)))
                                   (seq-filter
                                    (lambda (f)
                                      (let ((n (file-name-nondirectory f)))
                                        (and (not (backup-file-name-p n))
                                             (not (auto-save-file-name-p n))
                                             (not (string-prefix-p ".#" n)))))
                                    (directory-files-recursively
                                     root ".*" nil (if no-ignore t dir-pred)))))
                               roots))))
          (if files
              (find-file (completing-read
                          (if no-ignore "File (all): " "File: ")
                          files nil t))
            (message "No files found in workspace")))
      (message "No treemacs workspace active")))

  ;; Ripgrep across all treemacs workspace projects
  ;; Note: for single-file projects, adds the parent directory
  (defun my/treemacs-workspace-ripgrep (&optional use-consult)
    "Search in all treemacs workspace projects."
    (interactive "P")
    (if-let* ((workspace (treemacs-current-workspace))
              (projects (treemacs-workspace->projects workspace))
              (paths (delete-dups
                      (mapcar (lambda (path)
                                (if (file-directory-p path)
                                    path
                                  (file-name-directory path)))
                              (mapcar #'treemacs-project->path projects)))))
        (if use-consult
            (let ((consult-ripgrep-args
                   (concat consult-ripgrep-args " "
                           (mapconcat #'shell-quote-argument (cdr paths) " "))))
              (consult-ripgrep (car paths)))
          (let ((pattern (read-string "Search for: ")))
            (rg-run pattern "*" (car paths) nil nil
                    (mapcar #'shell-quote-argument (cdr paths)))))
      (user-error "No treemacs workspace or projects")))

  ;; Add workspace search to rg-menu
  (with-eval-after-load 'rg
    (transient-append-suffix 'rg-menu "d"
      '("w" "Workspace" my/treemacs-workspace-ripgrep))
    (transient-append-suffix 'rg-menu "w"
      '("W" "Workspace (consult)" (lambda () (interactive) (my/treemacs-workspace-ripgrep t))))))

;; Allow files (not just directories) as treemacs workspace roots
(with-eval-after-load 'treemacs
  (advice-add 'treemacs-toggle-node :around
              (lambda (orig-fun &rest args)
                (let* ((node (treemacs-node-at-point))
                       (path (treemacs-button-get node :path)))
                  (if (file-regular-p path)
                      (find-file path)
                    (apply orig-fun args))))))

(use-package treemacs-magit
  :after (treemacs magit)
  :ensure t)


;; Narrow/widen treemacs to a single project within the current workspace.
;; Mutates workspace in-place.  Writes a recovery file before narrowing so
;; even a hard kill / crash is recoverable: on next startup the hook restores
;; the workspace from the file, re-persists to disk, refreshes treemacs,
;; then drops the file.
(with-eval-after-load 'treemacs
  ;; Per-frame narrow state stored as frame parameters:
  ;;   my/treemacs--saved-projects  — original project list (nil = not narrowed)
  ;;   my/treemacs--saved-workspace — workspace object at narrow time
  ;;   my/treemacs--saved-ws-name   — original workspace name

  (defun my/treemacs--frame-narrowed-p (&optional frame)
    "Return non-nil if FRAME (default: selected) is in narrowed mode."
    (frame-parameter (or frame (selected-frame)) 'my/treemacs--saved-projects))

  (defun my/treemacs--frame-set-narrow-state (projects workspace ws-name &optional frame)
    "Store or clear narrow state on FRAME (default: selected)."
    (let ((f (or frame (selected-frame))))
      (set-frame-parameter f 'my/treemacs--saved-projects projects)
      (set-frame-parameter f 'my/treemacs--saved-workspace workspace)
      (set-frame-parameter f 'my/treemacs--saved-ws-name   ws-name)))

  (defconst my/treemacs--recovery-file
    (expand-file-name "treemacs-narrow-recovery.eld" user-emacs-directory)
    "Written before narrowing; deleted after restore. Survives hard kills.")

  (defun my/treemacs--write-recovery ()
    "Persist all currently-narrowed frames to the recovery file.
Each entry is (ws-name project-alist narrowed-name).  Multiple frames may
share the same workspace; entries are deduplicated by ws-name (first wins).
On crash, startup restore iterates the list and restores each workspace by name."
    (let ((seen   (make-hash-table :test #'equal))
          entries)
      (dolist (f (frame-list))
        (let ((projs   (frame-parameter f 'my/treemacs--saved-projects))
              (ws      (frame-parameter f 'my/treemacs--saved-workspace))
              (ws-name (frame-parameter f 'my/treemacs--saved-ws-name)))
          (when (and projs ws-name (not (gethash ws-name seen)))
            (puthash ws-name t seen)
            (push (list ws-name
                        (mapcar (lambda (p)
                                  (cons (treemacs-project->name p)
                                        (treemacs-canonical-path
                                         (treemacs-project->path p))))
                                projs)
                        (when ws (treemacs-workspace->name ws)))
                  entries))))
      (if entries
          (with-temp-file my/treemacs--recovery-file
            (print (nreverse entries) (current-buffer)))
        (my/treemacs--drop-recovery))))

  (defun my/treemacs--drop-recovery ()
    "Delete the recovery file if it exists."
    (when (file-exists-p my/treemacs--recovery-file)
      (delete-file my/treemacs--recovery-file)))

  (defun my/treemacs--set-workspace-projects (ws projects)
    "Set WS projects slot to PROJECTS.
Uses aset directly — setf on cl-defstruct accessors is unreliable in
interpreted init.el code even in Emacs 30 (gv expander not always registered).
Slot layout: [type-tag(0), name(1), projects(2)]."
    (aset ws 2 projects))

  (defun my/treemacs--rename-workspace (ws new-name)
    "Rename WS to NEW-NAME via `treemacs-do-rename-workspace'.
Signals an error if treemacs rejects the name."
    (pcase (treemacs-do-rename-workspace ws new-name)
      (`(invalid-name ,name)
       (error "Treemacs: invalid workspace name \"%s\"" name))
      (`(success ,_ ,_) nil)))

  (defun my/treemacs--restore-workspace-projects (&optional frame)
    "Restore saved projects for FRAME (default: selected frame).
Each frame tracks its own narrow state via frame parameters."
    (let* ((f            (or frame (selected-frame)))
           (saved-projs  (frame-parameter f 'my/treemacs--saved-projects))
           (saved-ws     (frame-parameter f 'my/treemacs--saved-workspace))
           (saved-name   (frame-parameter f 'my/treemacs--saved-ws-name)))
      (when saved-projs
        ;; Use the workspace pinned at narrow time — treemacs-current-workspace may
        ;; differ if the initial treemacs state hadn't fully settled when p was pressed.
        (let ((ws (or saved-ws (with-selected-frame f (treemacs-current-workspace)))))
          (my/treemacs--set-workspace-projects ws saved-projs)
          (when saved-name
            (my/treemacs--rename-workspace ws saved-name))
          (my/treemacs--frame-set-narrow-state nil nil nil f)
          (with-selected-frame f
            (when-let (buf (treemacs-get-local-buffer))
              (with-current-buffer buf (treemacs--consolidate-projects))))
          (treemacs--persist)
          ;; Update recovery file: removes this frame's entry (drops file if now empty)
          (my/treemacs--write-recovery)
          (message "Treemacs: workspace restored")))))

  (defun my/treemacs--startup-restore ()
    "If recovery file exists, restore all workspaces it describes.
Called from treemacs-post-buffer-init-hook after a hard kill while narrowed.
The recovery file stores a list of (ws-name project-alist narrowed-name).
For each entry, find the workspace by name (falling back to narrowed-name
if Emacs was killed while narrowed) and restore its full project list."
    (when (file-exists-p my/treemacs--recovery-file)
      (condition-case err
          (let ((entries (with-temp-buffer
                           (insert-file-contents my/treemacs--recovery-file)
                           (read (current-buffer)))))
            (dolist (data entries)
              (let* ((ws-name       (car data))
                     (np-list       (cadr data))
                     (narrowed-name (caddr data))
                     (ws            (or (treemacs--find-workspace-by-name ws-name)
                                        (and narrowed-name
                                             (treemacs--find-workspace-by-name narrowed-name)))))
                (if (not ws)
                    (message "Treemacs recovery: workspace \"%s\" not found, skipping" ws-name)
                  (my/treemacs--set-workspace-projects
                   ws
                   (mapcar (lambda (np)
                             (treemacs-project->create!
                              :name (car np)
                              :path (cdr np)
                              :path-status (treemacs--get-path-status (cdr np))))
                           np-list))
                  (when (and narrowed-name
                             (string= (treemacs-workspace->name ws) narrowed-name))
                    (treemacs-do-rename-workspace ws ws-name))
                  (message "Treemacs: workspace \"%s\" restored from recovery file" ws-name))))
            (treemacs--persist)
            (when-let (buf (treemacs-get-local-buffer))
              (with-current-buffer buf (treemacs--consolidate-projects)))
            (my/treemacs--drop-recovery))
        (error
         (message "Treemacs recovery failed (%s), dropping file" err)
         (my/treemacs--drop-recovery)))))

  (defun my/treemacs--scope-project-name (path)
    "Return the built-in project.el name of the project rooted at PATH.
Return nil when PATH is not itself the root of a project.el project,
e.g. a single .org note, or a directory nested inside a larger
project: there the built-in name would describe the enclosing project
rather than this one."
    (and (file-directory-p path)
         (require 'project nil t)
         (let ((pr (condition-case nil
                       (project-current nil path)
                     (error nil))))
           (when (and pr
                      (string-equal (treemacs-canonical-path (project-root pr))
                                    path))
             (project-name pr)))))

  (defun my/treemacs--scope-entry (path treemacs-name frame-p)
    "Return (LABEL NAME) for the project located at PATH.
TREEMACS-NAME is the name the treemacs workspace gives that project,
FRAME-P marks it as backing a buffer open in the current frame.
NAME is the built-in project.el name when it applies, else
TREEMACS-NAME.  LABEL shows that name, followed by the treemacs name
in parentheses when the two differ, followed by the path: the path
keeps the candidate recognisable and searchable, since orderless
matches literal substrings."
    (let* ((pname (my/treemacs--scope-project-name path))
           (name  (or pname treemacs-name)))
      (list (format "%s%s%s  %s"
                    (if frame-p "[frame] " "")
                    name
                    (if (and pname treemacs-name (not (string= pname treemacs-name)))
                        (format " (%s)" treemacs-name)
                      "")
                    path)
            name)))

  (defun my/treemacs-toggle-project-scope ()
    "Toggle between full workspace and single-project view.
Narrows the current workspace in-place (no workspace switching).
Writes a recovery file first so a hard kill cannot corrupt workspaces.
Prompts to pick a project; also offers the current buffer's project
if it lives outside the workspace.
Projects are labelled with their project.el name when known (with the
treemacs name in parentheses when it differs) followed by their path,
and those backing a buffer open in the current frame are tagged
[frame]."
    (interactive)
    (if (my/treemacs--frame-narrowed-p)
        (my/treemacs--restore-workspace-projects)
      ;; Build candidate list: workspace projects + projects from frame's windows
      (let* ((ws          (treemacs-current-workspace))
             (ws-projects (treemacs-workspace->projects ws))
             (ws-paths    (mapcar (lambda (p)
                                    (treemacs-canonical-path (treemacs-project->path p)))
                                  ws-projects))
             ;; Collect unique project roots from all non-treemacs windows on current frame
             (frame-roots (delete-dups
                           (delq nil
                                 (mapcar (lambda (w)
                                           (unless (eq (buffer-local-value
                                                        'major-mode (window-buffer w))
                                                       'treemacs-mode)
                                             (with-selected-window w
                                               (treemacs--find-current-user-project))))
                                         (window-list)))))
             ;; Canonical paths of the projects backing those open buffers
             (frame-paths (delete-dups
                           (mapcar #'treemacs-canonical-path frame-roots)))
             ;; candidate = (LABEL PATH NAME)
             (candidates  (mapcar (lambda (p)
                                    (let* ((path  (treemacs-canonical-path
                                                   (treemacs-project->path p)))
                                           (tname (treemacs-project->name p))
                                           (entry (my/treemacs--scope-entry
                                                   path tname
                                                   (and (member path frame-paths) t))))
                                      (list (car entry) path (cdr entry))))
                                  ws-projects)))
        ;; Append frame-window roots not already in the workspace
        (dolist (root frame-paths)
          (unless (member root ws-paths)
            (let ((entry (my/treemacs--scope-entry
                          root (treemacs--filename root) t)))
              (push (list (car entry) root (cdr entry)) candidates))))
        (unless candidates (user-error "No projects found"))
        (let* ((orig-name (treemacs-workspace->name ws))
               (chosen    (completing-read
                           (format "Narrow [%s] to: " orig-name)
                           (mapcar #'car candidates) nil t))
               (entry      (assoc chosen candidates))
               (path         (nth 1 entry))
               (project-name (nth 2 entry))
               (narrowed-name (format "project:%s" project-name)))
          ;; Store state on this frame FIRST so write-recovery can include it
          (my/treemacs--frame-set-narrow-state ws-projects ws orig-name)
          ;; Write recovery BEFORE mutating the workspace (narrowed-name not set yet,
          ;; so startup restore will find it under orig-name)
          (my/treemacs--write-recovery)
          (treemacs--show-single-project path (treemacs--filename path))
          ;; Rename workspace so the user can see they are in narrowed mode
          (my/treemacs--rename-workspace ws narrowed-name)
          ;; Rewrite so the recovery entry now carries narrowed-name for hard-kill lookup
          (my/treemacs--write-recovery)
          (message "Treemacs: narrowed to \"%s\"" project-name)))))

  ;; Restore ALL narrowed frames on graceful quit before treemacs writes its persist file
  (defun my/treemacs--restore-all-frames ()
    (dolist (f (frame-list))
      (my/treemacs--restore-workspace-projects f)))
  (add-hook 'kill-emacs-hook #'my/treemacs--restore-all-frames)

  ;; Restore on startup if a recovery file was left by a hard kill
  (add-hook 'treemacs-post-buffer-init-hook #'my/treemacs--startup-restore)

  ;; Guard stale annotation timer (overlays detach after workspace mutation)
  (advice-add 'treemacs--apply-annotations-deferred :before-while
              (lambda (btn &rest _)
                (and btn (overlayp btn) (overlay-buffer btn)))
              '((name . my/treemacs-guard-annotation-timer)))

  (define-key treemacs-mode-map (kbd "p") #'my/treemacs-toggle-project-scope))

;conflict with my/copy-buffer-path, use p on treemacs window instead..
;(global-set-key (kbd "C-c p") #'my/treemacs-toggle-project-scope)  ;; narrow/widen treemacs project scope

;; Total Commander integration in treemacs
(with-eval-after-load 'treemacs
  (defun treemacs-open-with-totalcmd ()
    "Open current treemacs node with Total Commander."
    (interactive)
    (-when-let (path (treemacs--prop-at-point :path))
      (my/open-with-totalcmd path)))

  (define-key treemacs-mode-map (kbd "o t") 'treemacs-open-with-totalcmd)

  (defun treemacs-rightclick-menu--add-totalcmd (orig-fun event)
    "Advice to add Total Commander to the treemacs right-click menu."
    (cl-letf* ((orig-easy-menu-create-menu (symbol-function 'easy-menu-create-menu))
               ((symbol-function 'easy-menu-create-menu)
                (lambda (menu-name menu-items &rest args)
                  (let ((modified-items
                         (mapcar
                          (lambda (item)
                            (if (and (listp item)
                                     (stringp (car item))
                                     (string= (car item) "Open With"))
                                (append item
                                        '(["Open with Total Commander" treemacs-open-with-totalcmd
                                           :help "Open with Total Commander"]))
                              item))
                          menu-items)))
                    (apply orig-easy-menu-create-menu menu-name modified-items args)))))
      (funcall orig-fun event)))

  (advice-add 'treemacs-rightclick-menu :around #'treemacs-rightclick-menu--add-totalcmd))


;;; Terminal
;; NOTE: eat requires --with-modules + ConPTY (not available in scoop GNU binary).
;; Switch to MSYS2 ucrt64 Emacs to enable eat + lazygit/fzf in-buffer.
;; See EMACS-WINDOWS.md for instructions.
;;;; TODO eat
;; (use-package eat :ensure t)

;; lazygit: open in external terminal at project root
;; Prefers Windows Terminal (wt); falls back to a plain cmd window.
;; Arrow key fix for ConEmu: Settings → Environment → add: set TERM=xterm-256color
;;   or disable Settings → Features → "Inject ConEmuHk"
(defun my/lazygit ()
  "Open lazygit in an external terminal at current project root.
Uses Windows Terminal (wt) if available, otherwise cmd."
  (interactive)
  (let ((root (or (when (project-current) (project-root (project-current)))
                  default-directory)))
    (if (executable-find "wt")
        (start-process "lazygit" nil "wt" "-F" "-d" root "lazygit")
      (let ((default-directory root))
        (start-process "lazygit" nil "cmd" "/c" "start" "cmd" "/k" "lazygit")))))


;;; Notes & Org

;;; Calendar
(setq calendar-week-start-day 1
      calendar-intermonth-text
      '(propertize
        (format "%2d"
                (car
                 (calendar-iso-from-absolute
                  (calendar-absolute-from-gregorian (list month day year)))))
        'font-lock-face 'font-lock-function-name-face))

;;; Images
(defun my/reset-images ()
  "Try to reset org image machinery"
  (interactive)
  (clear-image-cache t)
  (org-redisplay-inline-images)
    )
;;; ImageMagick
;; ImageMagick 7 uses "magick" instead of "convert"
(when (eq system-type 'windows-nt)
  (setq imagemagick-convert-program "magick"))

(when (fboundp 'imagemagick-types)
  (imagemagick-register-types))

;; Allow #+ATTR_ORG to control image width
(setq org-image-actual-width nil)

;;; Org Download
;; Paste images from clipboard into org files
(use-package org-download :ensure t
  :bind (("C-c y" . org-download-clipboard))
  :config
  (setq org-download-method 'directory)
  (setq org-download-image-dir "./images/")
  (setq org-download-heading-lvl nil)
  (setq org-download-image-attr-list nil)
  (setq org-download-annotate-function (lambda (link) ""))

  (defun org-download-file-format-default (filename)
    "Generate filename with heading and timestamp."
    (let* ((heading (or (org-get-heading t t t t) "image"))
           (clean-heading (replace-regexp-in-string "[^a-zA-Z0-9]" "_" heading))
           (timestamp (format-time-string "%Y%m%d_%H%M%S"))
           (extension (file-name-extension filename t)))
      (format "%s_%s%s" clean-heading timestamp extension)))

  (setq org-download-file-format-function 'org-download-file-format-default))

;;; Org Capture
(defun my/coaching-dir ()
  "Coaching folder in OneDrive, resolved from env to avoid hardcoded user paths."
  (expand-file-name "02-jmy/coaching/"
                    (or (getenv "OneDriveCommercial") (getenv "OneDrive")
                        (expand-file-name "OneDrive" "~"))))

(defun my/coaching-template ()
  "Return the contents of the coaching template file as a string."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "coaching-etml-template.org" (my/coaching-dir)))
    (buffer-string)))

(defun my/coaching-file ()
  (setq my/coaching-student (read-string "Élève: "))
  (expand-file-name (format "coaching-%s.org" my/coaching-student) (my/coaching-dir)))

(setq org-capture-templates
      '(("t" "Todo" entry (file "~/org/inbox.org")
         "* TODO %^{Title}\nSCHEDULED: %^{Scheduled}t\n%i%?")
        ("c" "Coaching ETML" plain
         (file my/coaching-file)
         (function my/coaching-template)
         :no-save t
         :jump-to-captured t
         :hook (org-fold-hide-drawer-all flyspell-mode)
         :after-finalize (lambda ()
                           (run-with-timer 0.5 nil 'org-fold-hide-drawer-all)
                           (run-with-timer 0.5 nil 'flyspell-mode)))
        ("n" "New note (with Denote)" plain
         (file denote-last-path)
         #'denote-org-capture
         :no-save nil
         :immediate-finish nil
         :kill-buffer t
         :jump-to-captured nil)))

;; Random sort key for org tables
(defun my/random-sort-key (x)
  "Return random number for sorting."
  (random 100000))

;;; Org Settings
(with-eval-after-load 'org
  (setq org-todo-keywords
        '((sequence "TODO(t)" "WIP(i)" "WAIT(w@/!)" "|" "DONE(d)" "DROP(r)")))
  (setq org-use-fast-todo-selection 'expert)
  ;; SSH links: C-c C-o terminal, C-u TRAMP ~, C-u C-u TRAMP sudo /
  (org-link-set-parameters "ssh" :follow #'my/ssh-follow))

;;; SSH shortcuts (terminal + TRAMP from the same `ssh:' org links)
(defvar my/ssh-shortcuts-file
  "~/org/kb/20250918T163943--ssh__favori_lien_reseau_ssh.org"
  "Org file whose `ssh:' links are offered by `my/ssh-tramp'.")

;; ssh comes from PATH: Scoop's OpenSSH is first there, so it reaches the
;; Windows agent that KeePass fills (Git's ssh would not).
(with-eval-after-load 'tramp
  ;; Some hosts (e.g. Elara) end their login prompt with an OSC sequence such
  ;; as iTerm2's "ESC]1337;CurrentDir=/ BEL": the default pattern then never
  ;; matches and TRAMP hangs on "Opening connection".  Accept trailing OSCs.
  (setq tramp-shell-prompt-pattern
        (concat tramp-shell-prompt-pattern
                "\\(?:\e\\][^\a\e]*\\(?:\a\\|\e\\\\\\)\\)*")
        tramp-connection-timeout 20))   ; bound the freeze if a login stalls

;; Leave no copies of remote files on servers (a `.env~' holds the secrets
;; too) and no `.#file' lock links.  Auto-saves already go to a local temp dir.
(setq backup-enable-predicate
      (lambda (name)
        (and (not (file-remote-p name)) (normal-backup-enable-predicate name)))
      remote-file-name-inhibit-locks t)

;; TRAMP freezes Emacs while it logs in, so a background ssh first checks the
;; host answers (network, host key) before handing over to TRAMP.
(defun my/ssh-tramp-open (target &optional sudo)
  "Open TARGET (\"user@host[:port]\") over TRAMP: ~, or with SUDO / as root."
  (unless (string-match "\\`\\(\\(?:.*@\\)?\\([^:@]+\\)\\)\\(?::\\([0-9]+\\)\\)?\\'"
                        target)
    (user-error "Invalid SSH target: %s" target))
  (let* ((dest (match-string 1 target))
         (host (match-string 2 target))
         (port (match-string 3 target))
         (hop (concat "/sshx:" dest (and port (concat "#" port))))
         (path (if sudo (format "%s|sudo:%s:/" hop host) (concat hop ":~/"))))
    (message "SSH: checking %s..." target)
    (make-process
     :name (concat "ssh-probe " target)
     :buffer (generate-new-buffer " *ssh-probe*")
     :connection-type 'pipe
     :command `("ssh" "-o" "BatchMode=yes" "-o" "ConnectTimeout=10"
                ,@(and port (list "-p" port)) ,dest "true")
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (let ((out (with-current-buffer (process-buffer proc)
                      (string-trim (buffer-string)))))
           (kill-buffer (process-buffer proc))
           ;; Password-only hosts fail BatchMode: TRAMP can still prompt.
           (if (or (zerop (process-exit-status proc))
                   (string-match-p "Permission denied" out))
               (progn (message "SSH: opening %s" path) (dired path))
             (message "SSH %s failed: %s" target
                      (car (last (split-string out "\n" t)))))))))))

(defun my/ssh-follow (target &optional arg)
  "Open ssh link TARGET in a terminal, or with prefix ARG over TRAMP.
\\[universal-argument] opens the home directory, twice opens / with sudo.
Without an `ssh-connect' command, TRAMP is used in every case."
  (if (or arg (not (executable-find "ssh-connect")))
      (my/ssh-tramp-open target (equal arg '(16)))
    (start-process "ssh-connect" nil "ssh-connect" target)))

(defun my/ssh-shortcuts ()
  "Return an alist of (LABEL . TARGET) from `my/ssh-shortcuts-file'."
  (with-temp-buffer
    (insert-file-contents my/ssh-shortcuts-file)
    (let (shortcuts)
      (while (re-search-forward
              "\\[\\[ssh:\\([^]]+\\)\\]\\[\\([^]]+\\)\\]\\]" nil t)
        (push (cons (format "%s  (%s)" (match-string 2) (match-string 1))
                    (match-string 1))
              shortcuts))
      (nreverse shortcuts))))

(defun my/ssh-tramp (&optional sudo)
  "Pick an ssh shortcut and open it over TRAMP.  With prefix SUDO, open / as root."
  (interactive "P")
  (let* ((shortcuts (my/ssh-shortcuts))
         (label (completing-read "SSH: " shortcuts nil t)))
    (my/ssh-tramp-open (cdr (assoc label shortcuts)) sudo)))

(setq org-refile-targets '((nil :maxlevel . 9)
                            (org-agenda-files :maxlevel . 9)))

;; Agenda files list (relative to org-directory = ~/org)
(setq org-agenda-files "~/org/agenda-files.txt")

(setq org-agenda-sorting-strategy '(deadline-up scheduled-up priority-down todo-state-down))
(setq org-columns-default-format "%50ITEM %TODO %SCHEDULED %DEADLINE %TAGS")
(setq org-startup-indented t)

;;; Denote
;; https://protesilaos.com/emacs/denote
(use-package denote :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind
  (("C-c n n" . denote)
   ("C-c n r" . denote-rename-file)
   ("C-c n l" . denote-link)
   ("C-c n b" . denote-backlinks)
   ("C-c n d" . denote-dired))
  :config
  (setq denote-directory (expand-file-name "~/org/kb"))
  ;; consult-find doesn't work well on Windows (uses Windows find, not gfind)
  (setq consult-denote-find-command 'consult-fd)
  (denote-rename-buffer-mode 1))
(use-package denote-regexp
  :ensure t
  )
(use-package denote-explore
  :ensure t
  :bind
  (;; Statistics
   ("C-c e s n" . denote-explore-count-notes)
   ("C-c e s k" . denote-explore-count-keywords)
   ("C-c e s e" . denote-explore-barchart-filetypes)
   ("C-c e s w" . denote-explore-barchart-keywords)
   ("C-c e s t" . denote-explore-barchart-timeline)
   ;; Random walks
   ("C-c e w n" . denote-explore-random-note)
   ("C-c e w r" . denote-explore-random-regex)
   ("C-c e w l" . denote-explore-random-link)
   ("C-c e w k" . denote-explore-random-keyword)
   ;; Janitor
   ("C-c e j d" . denote-explore-duplicate-notes)
   ("C-c e j D" . denote-explore-duplicate-notes-dired)
   ("C-c e j l" . denote-explore-missing-links)
   ("C-c e j z" . denote-explore-zero-keywords)
   ("C-c e j s" . denote-explore-single-keywords)
   ("C-c e j r" . denote-explore-rename-keywords)
   ("C-c e j y" . denote-explore-sync-metadata)
   ("C-c e j i" . denote-explore-isolated-files)
   ;; Visualise
   ("C-c e n" . denote-explore-network)
   ("C-c e r" . denote-explore-network-regenerate)
   ("C-c e d" . denote-explore-barchart-degree)
   ("C-c e b" . denote-explore-barchart-backlinks)))

;;; Notifications
;; Uses external PowerShell BurntToast on Windows, terminal-notifier on macOS,
;; notify-send on Linux. Driven by org-wild-notifier for scheduled TODO alerts.
(defun my/toast (info)
  "Display a notification using the appropriate method for each platform."
  (let* ((title (plist-get info :title))
         (message (plist-get info :message)))
    (cond
     ((eq system-type 'darwin)
      (if (executable-find "terminal-notifier")
          (start-process-shell-command
           "notification" nil
           (format "terminal-notifier -title %s -message %s -sender org.gnu.Emacs"
                   (shell-quote-argument title)
                   (shell-quote-argument message)))
        (start-process-shell-command
         "notification" nil
         (format "osascript -e 'display notification \"%s\" with title \"%s\"'"
                 (replace-regexp-in-string "\"" "\\\\\"" message)
                 (replace-regexp-in-string "\"" "\\\\\"" title)))))
     ((eq system-type 'windows-nt)
      (let ((toast-script-path "c:\\ws\\code\\powershell\\toaster\\toast.ps1")
            (emacs-exe-path "C:\\ws\\apps\\scoop\\apps\\emacs\\current\\bin\\runemacs.exe")
            ;; Prefer Windows PowerShell 5.1 (starts ~100ms faster); fall back to
            ;; pwsh 7 should Windows ever drop it.
            (ps-exe (or (executable-find "powershell") (executable-find "pwsh")))
            ;; Unset PSModulePath: when Emacs is started from pwsh 7 it inherits
            ;; pwsh's module path, and Windows PowerShell then can't see BurntToast.
            (process-environment (cons "PSModulePath" process-environment)))
        (cond
         ((null ps-exe)
          (message "Notification: %s - %s" title message))
         ((and (file-exists-p toast-script-path)
               (file-exists-p emacs-exe-path))
          (start-process "toast-notification" nil ps-exe
                         "-NoProfile" "-ExecutionPolicy" "Bypass"
                         "-File" toast-script-path
                         "-Title" title
                         "-Message" message
                         "-AppID" emacs-exe-path))
         (t
          (start-process
           "notification" nil ps-exe "-NoProfile" "-Command"
           (format "Add-Type -AssemblyName System.Windows.Forms; [System.Windows.Forms.MessageBox]::Show('%s', '%s')"
                   (replace-regexp-in-string "'" "''" message)
                   (replace-regexp-in-string "'" "''" title)))))))
     ((eq system-type 'gnu/linux)
      (if (executable-find "notify-send")
          (start-process-shell-command
           "notification" nil
           (format "notify-send %s %s"
                   (shell-quote-argument title)
                   (shell-quote-argument message)))
        (message "Notification: %s - %s" title message)))
     (t
      (message "Notification: %s - %s" title message)))))

(use-package org-alert :ensure t
  :config
  (alert-define-style 'xtoast
                      :title "X platform Toast Notification (windows persistent)"
                      :notifier #'my/toast)
  (setq alert-default-style 'xtoast))

;; org-wild-notifier: alert for scheduled org items
;; Requires: Install-Module -Name BurntToast (handled by toast.ps1)
(use-package org-wild-notifier
  :ensure (:host github :repo "jonathanMelly/org-wild-notifier.el")
  :config
  (setq org-wild-notifier-alert-time '(1440 600 60 5 3))
  (setq org-wild-notifier-day-wide-alert-times
        '("07:00" "08:00" "09:31" "10:00" "12:00" "15:00" "17:30" "20:00" "22:00"))
  (org-wild-notifier-mode 1))


;;; Spell
(setq ispell-program-name "aspell")
(setq ispell-dictionary "fr_CH")

(defun my/switch-lang ()
  (interactive)
  (let ((new (if (string-match "fr_CH" (or ispell-current-dictionary ispell-dictionary))
                 "en_US" "fr_CH")))
    (ispell-change-dictionary new)
    (message "Dictionary: %s" new)))

;; guess-language: auto-detect language (hooks disabled — too slow in practice)
(use-package guess-language
  :ensure t
  :config
  (setq guess-language-languages '(en fr))
  (setq guess-language-langcodes
        '((en . ("en_US" "English"))
          (fr . ("fr_CH" "Français")))))
;; To enable: (add-hook 'text-mode-hook #'guess-language-mode)

(defun consult-dictionary ()
  "Simple dictionary chooser between English US and French CH."
  (interactive)
  (let* ((dictionaries '("en_US" "fr_CH"))
         (choice (consult--read dictionaries
                                :prompt "Dictionary: "
                                :require-match t)))
    (ispell-change-dictionary choice)
    (message "Dictionary: %s" choice)))

(use-package flyspell-correct
  :ensure t
  :after flyspell
  :bind (:map flyspell-mode-map
              ("C-."     . flyspell-correct-at-point)
              ("C-M-i"   . flyspell-correct-at-point)
              ("C-c $"   . flyspell-correct-wrapper)))

(use-package consult-flyspell
  :ensure t
  :after (consult flyspell)
  :bind (:map flyspell-mode-map
              ("C-c C-s" . consult-flyspell))
  :config
  (setq consult-flyspell-select-function 'flyspell-correct-at-point))


;;; AI
;; gptel: minimal Claude integration as default
(use-package gptel
  :ensure (:host github :repo "karthink/gptel")
  :config
  (setq gptel-model 'claude-sonnet-4-20250514
        gptel-backend (gptel-make-anthropic "Claude"
                        :stream t
                        :key #'gptel-api-key-from-auth-source
                        :request-params '(:tools [(:type "web_search_20250305"
                                                         :name "web_search"
                                                         :max_uses 3)])))
  ;; available built-in tools: 'bash_20250124', 'text_editor_20250124', 'web_search_20250305'
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "@me\n")
  (setf (alist-get 'org-mode gptel-response-prefix-alist) "@mac\n")
  :bind (("C-c q"   . gptel)
         ("C-c Q"   . gptel-send)
         ("C-c M-q" . gptel-menu)
         ("C-c C-Q" . gptel-request)))


;;; LSP & Code Quality
(use-package eglot
  :hook (yaml-ts-mode . (lambda ()
                          (eglot-ensure)
                          (flymake-mode 1)
                          (setq-local tab-width 2)
                          (setq-local indent-tabs-mode nil)
                          (setq-local standard-indent 2)))
  :bind (:map eglot-mode-map
              ;; Navigation
              ("C-c l d" . eglot-find-declaration)
              ("C-c l i" . eglot-find-implementation)
              ("C-c l t" . eglot-find-typeDefinition)
              ;; Code actions & refactoring
              ("C-c l r" . eglot-rename)
              ("C-c l a" . eglot-code-actions)
              ("C-c l o" . eglot-code-action-organize-imports)
              ("C-c l q" . eglot-code-action-quickfix)
              ;; Formatting
              ("C-c l f" . eglot-format)
              ("C-c l F" . eglot-format-buffer)
              ;; Documentation
              ("C-c l h" . eldoc)
              ("C-c l H" . eldoc-doc-buffer)
              ;; Server management
              ("C-c l s" . eglot-shutdown)
              ("C-c l S" . eglot-shutdown-all)
              ("C-c l R" . eglot-reconnect)
              ;; Workspace
              ("C-c l w r" . eglot-workspace-restart)
              ("C-c l w s" . eglot-signal-didChangeConfiguration)
              ;; Diagnostics
              ("C-c l e" . eglot-stderr-buffer)
              ("C-c l E" . eglot-events-buffer)))

(use-package consult-eglot :ensure t)

;; Windows: tune eglot connection handling
(when (eq system-type 'windows-nt)
  (setq eglot-sync-connect nil)
  (setq eglot-connect-timeout 60))

;; Windows Emacs can only run ~30 subprocesses at once; past that every
;; make-process (timers, toasts, magit...) fails with "Too many open files".
;; Opening many projects (e.g. one omnisharp per student repo) used to leak
;; one server each, so shut a server down with its last buffer and keep only
;; the N most recently started ones alive.
(setq eglot-autoshutdown t)

(defvar my/eglot-max-servers 5
  "Maximum number of live eglot servers; the oldest are shut down beyond it.")
(defvar my/eglot--servers nil
  "Live eglot servers, most recently started first.")

(defun my/eglot-limit-servers (server)
  "Record SERVER and shut down the oldest servers beyond `my/eglot-max-servers'."
  (setq my/eglot--servers
        (cons server (seq-filter #'jsonrpc-running-p
                                 (delq server my/eglot--servers))))
  (let ((extra (nthcdr my/eglot-max-servers my/eglot--servers)))
    (when extra
      (setq my/eglot--servers (butlast my/eglot--servers (length extra)))
      (run-at-time 0 nil
                   (lambda ()
                     (dolist (s extra)
                       (when (jsonrpc-running-p s)
                         (ignore-errors (eglot-shutdown s nil 2)))))))))

(add-hook 'eglot-connect-hook #'my/eglot-limit-servers)

;; Where watches lock folders (`my/file-watches-lock-dirs'), refuse the
;; servers' file watch requests: eglot would watch every project directory.
;; Accepted silently, so the server keeps relying on the client instead of
;; starting its own watchers. Files changed outside Emacs are seen when opened.
(when my/file-watches-lock-dirs
  (with-eval-after-load 'eglot
    (cl-defmethod eglot-register-capability
      ((_server eglot-lsp-server) (_method (eql workspace/didChangeWatchedFiles))
       _id &rest _)
      (list t "file watches disabled"))))

(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode 1))

(use-package yasnippet-snippets :ensure t)

(use-package browse-at-remote :ensure t)


;;; Languages

;;; Treesitter
;; Built-in tree-sitter (Emacs 29+). Grammars are DLLs in <user-emacs-directory>/tree-sitter.
;; Revisions are pinned to ABI 14 releases: grammars generated by tree-sitter >= 0.25
;; (ABI 15) do not load with the libtree-sitter.dll shipped in the Windows Emacs build.
;; Pinned versions also have C-only scanners, so no libstdc++-6.dll dependency.
;; Install missing grammars: M-x my/treesit-install-grammars (C-u to rebuild all).
;; Needs git + gcc; then restart Emacs (the file associations are set at startup).
(when (and (fboundp 'treesit-available-p) (treesit-available-p))
  ;; Let treesit-install-language-grammar find MinGW gcc
  (let ((mingw "C:/ws/apps/rust/mingw64/bin"))
    (when (and (not (executable-find "gcc")) (file-directory-p mingw))
      (add-to-list 'exec-path mingw)
      (setenv "PATH" (concat (convert-standard-filename mingw) path-separator (getenv "PATH")))))

  (setq treesit-language-source-alist
        '((rust       "https://github.com/tree-sitter/tree-sitter-rust"       "v0.23.3")
          (python     "https://github.com/tree-sitter/tree-sitter-python"     "v0.23.6")
          (go         "https://github.com/tree-sitter/tree-sitter-go"         "v0.23.4")
          (gomod      "https://github.com/camdencheek/tree-sitter-go-mod"     "v1.1.0") ; loaded by go-ts-mode
          (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "v0.23.1")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "typescript/src")
          (tsx        "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src")
          (c          "https://github.com/tree-sitter/tree-sitter-c"          "v0.23.4")
          (cpp        "https://github.com/tree-sitter/tree-sitter-cpp"        "v0.23.4")
          (java       "https://github.com/tree-sitter/tree-sitter-java"       "v0.23.5")
          (json       "https://github.com/tree-sitter/tree-sitter-json"       "v0.24.8")
          (yaml       "https://github.com/tree-sitter-grammars/tree-sitter-yaml" "v0.7.0")))

  (defun my/treesit-install-grammars (&optional force)
    "Build every grammar in `treesit-language-source-alist' that does not load.
With prefix arg FORCE, rebuild all of them."
    (interactive "P")
    (dolist (recipe treesit-language-source-alist)
      (let ((lang (car recipe)))
        (when (or force (not (treesit-language-available-p lang)))
          (message "treesit: building %s..." lang)
          (condition-case err
              (treesit-install-language-grammar lang)
            (error (message "treesit: %s failed: %s" lang (error-message-string err)))))))
    (message "treesit: done — restart Emacs to use the new grammars"))

  ;; Only switch a file type to its -ts-mode when the grammar actually loads,
  ;; otherwise keep the regular mode (no more "Cannot activate tree-sitter" warnings).
  (pcase-dolist (`(,lang ,regexp ,mode)
                 '((rust       "\\.rs\\'"    rust-ts-mode)
                   (python     "\\.py\\'"    python-ts-mode)
                   (go         "\\.go\\'"    go-ts-mode)
                   (javascript "\\.js\\'"    js-ts-mode)
                   (typescript "\\.ts\\'"    typescript-ts-mode)
                   (tsx        "\\.tsx\\'"   tsx-ts-mode)
                   (c          "\\.c\\'"     c-ts-mode)
                   (cpp        "\\.cpp\\'"   c++-ts-mode)
                   (java       "\\.java\\'"  java-ts-mode)
                   (json       "\\.json\\'"  json-ts-mode)
                   (yaml       "\\.ya?ml\\'" yaml-ts-mode)))
    (when (treesit-language-available-p lang)
      (add-to-list 'auto-mode-alist (cons regexp mode)))))

;;; .env / dotenv
(use-package dotenv-mode :ensure t)

;;; JSON
;; json-mode as fallback when tree-sitter is unavailable
(use-package json-mode
  :ensure t
  :config
  (setq json-reformat:indent-width 2))

(when (fboundp 'json-ts-mode)
  (add-hook 'json-ts-mode-hook #'eglot-ensure))

; linked to C:\ws\apps\scoop\persist\emacs\.emacs.d-jmy-beta1\win32-install-deps-lsp.cmd
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(json-mode   . ("vscode-json-languageserver" "--stdio")))
  (add-to-list 'eglot-server-programs
               '(json-ts-mode . ("vscode-json-languageserver" "--stdio")))


  ;; Ensure 'typescript-language-server' is in your system PATH
  (add-to-list 'eglot-server-programs
               '(typescript-ts-mode . ("typescript-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs
               '(tsx-ts-mode . ("typescript-language-server" "--stdio")))

  (add-to-list 'eglot-server-programs
               '(yaml-ts-mode . ("yaml-language-server" "--stdio")))
  
  (setq-default eglot-workspace-configuration
                '(:json (:schemas [] :validate (:enable t)))))

;;; Markdown
;; https://jblevins.org/projects/markdown-mode/
(use-package markdown-mode
  :ensure t
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'"       . markdown-mode))
  :init
  (setq markdown-command '("pandoc" "--from=gfm" "--to=html5"))
  (setq markdown-split-window-direction 'below)
  (setq markdown-live-preview-delete-export 'delete-on-export)
  :bind (:map markdown-mode-map
              ("C-c C-e"       . markdown-do)
              ("C-c C-v d"     . markdown-insert-gfm-code-block)
              ("C-c C-v c"     . markdown-insert-code)
              ("C-<return>"    . markdown-insert-header-respect-content)
              ("M-<left>"      . markdown-promote)
              ("M-<right>"     . markdown-demote)
              ("M-<up>"        . markdown-move-up)
              ("M-<down>"      . markdown-move-down)
              ("C-c y"         . markdown-paste-clipboard-image)
              ("C-c C-x C-v"   . markdown-toggle-inline-images))
  ;; Remove backtick electric pairing — causes issues in markdown
  :hook (markdown-mode . (lambda ()
                           (setq-local electric-pair-pairs
                                       (remove '(?` . ?`) electric-pair-pairs))))
  :config
  (defun markdown-insert-header-respect-content ()
    "Insert a new header after the current section, like org C-RET."
    (interactive)
    (let ((current-level (markdown-outline-level)))
      (if current-level
          (progn
            (markdown-end-of-subtree)
            (unless (bolp) (newline))
            (newline)
            (insert (make-string current-level ?#) " "))
        (end-of-line)
        (newline 2)
        (insert "# ")))))

;; Smart markdown link insertion with file autocompletion
(defvar markdown-smart-links-search-paths
  '("." "~/Documents" "~/Notes")
  "Search paths for markdown files.")

(defcustom markdown-smart-links-file-extensions
  "\\.\\(mdx?\\|cs\\|pptx?\\|txt\\|exe\\|zip\\|pdf\\|docx?\\|mkv\\|mp4\\)$"
  "Regex of file extensions to include in link candidates."
  :type 'string
  :group 'markdown)

(defun markdown-smart-links--collect-files ()
  "Collect candidate files for link insertion.
Strategy:
1. In a Git project: use project-files (fast, respects .gitignore).
2. Otherwise: recurse through markdown-smart-links-search-paths.
Always adds open buffers and recentf history."
  (let ((files '())
        (ext-regexp markdown-smart-links-file-extensions))
    (cl-labels ((safe-rec-files (dir)
                  (let ((result '()))
                    (dolist (entry (directory-files dir t "^\\.[^.]"))
                      (if (file-directory-p entry)
                          (unless (string-match-p "/\\(node_modules\\|vendor\\)/" entry)
                            (setq result (append result (safe-rec-files entry))))
                        (when (string-match-p ext-regexp entry)
                          (push entry result))))
                    result)))
      (if (and (fboundp 'project-current) (project-current))
          (let* ((proj (project-current))
                 (root (project-root proj))
                 (proj-files (project-files proj)))
            (setq files
                  (delq nil
                        (mapcar (lambda (f)
                                  (when (string-match-p ext-regexp f)
                                    (concat root f)))
                                proj-files))))
        (dolist (path markdown-smart-links-search-paths)
          (when (file-directory-p (expand-file-name path))
            (setq files (append files (safe-rec-files (expand-file-name path)))))))
      (dolist (buffer (buffer-list))
        (when (and (buffer-file-name buffer)
                   (string-match-p ext-regexp (buffer-file-name buffer)))
          (push (buffer-file-name buffer) files)))
      (when (bound-and-true-p recentf-list)
        (dolist (file recentf-list)
          (when (string-match-p ext-regexp file)
            (push file files)))))
    (delete-dups files)))

(defun markdown-smart-insert-link ()
  "Smart markdown-insert-link with file autocompletion."
  (interactive)
  (let* ((region-active (use-region-p))
         (region-text (when region-active
                        (buffer-substring-no-properties (region-beginning) (region-end))))
         (link-data (markdown-smart-links--get-link-at-point))
         (existing-text (plist-get link-data :text))
         (existing-url (plist-get link-data :url))
         (link-start (plist-get link-data :start))
         (link-end (plist-get link-data :end))
         (files (markdown-smart-links--collect-files))
         (candidates (mapcar (lambda (f)
                               (cons (markdown-smart-links--format-candidate f) f))
                             files))
         (choice (completing-read "Lien vers: " candidates nil nil existing-url))
         (selected (cdr (assoc choice candidates)))
         (is-file (when (and (not selected) (not (string-empty-p choice)))
                    (let ((abs-path (if (file-name-absolute-p choice)
                                        choice
                                      (expand-file-name choice (file-name-directory (buffer-file-name))))))
                      (and (file-exists-p abs-path)
                           (string-match-p markdown-smart-links-file-extensions abs-path)
                           abs-path)))))
    (when (or selected is-file (not (string-empty-p choice)))
      (when region-active
        (delete-region (region-beginning) (region-end)))
      (when (and link-start link-end (not region-active))
        (delete-region link-start link-end))
      (if (or selected is-file)
          (let* ((target-file (or selected is-file))
                 (is-markdown (string-match-p "\\.mdx?$" target-file))
                 (heading (when is-markdown
                            (markdown-smart-links--choose-heading target-file)))
                 (current-file (buffer-file-name))
                 (link-target (if current-file
                                  (file-relative-name target-file (file-name-directory current-file))
                                target-file))
                 (anchor (if (and heading (not (string-empty-p heading)))
                             (concat "#" (replace-regexp-in-string
                                         "[^a-zA-Z0-9-]" "-" (downcase heading)))
                           ""))
                 (default-text (or region-text existing-text
                                   (if (string-empty-p anchor)
                                       (file-name-base target-file)
                                     heading)))
                 (text (read-string "Texte du lien (optionnel): " default-text))
                 (final-text (if (string-empty-p text) default-text text)))
            (insert (format "[%s](%s%s)" final-text link-target anchor)))
        (let* ((default-text (or region-text existing-text choice))
               (text (read-string "Texte du lien (optionnel): " default-text))
               (final-text (if (string-empty-p text) default-text text)))
          (insert (format "[%s](%s)" final-text choice)))))))

(defun markdown-smart-links--extract-headings (file)
  "Extract headings from a markdown FILE."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((headings '()))
        (goto-char (point-min))
        (while (re-search-forward "^\\(#+\\)\\s-+\\(.+\\)$" nil t)
          (let ((level (length (match-string 1)))
                (title (string-trim (match-string 2))))
            (push (cons (format "%s %s" (make-string level ?#) title) title)
                  headings)))
        (nreverse headings)))))

(defun markdown-smart-links--format-candidate (file)
  "Format a file path for display in completing-read."
  (let* ((relative (file-relative-name file))
         (basename (file-name-nondirectory file))
         (dir (file-name-directory relative)))
    (concat basename
            (when dir (propertize (concat " (" dir ")") 'face 'font-lock-comment-face))
            (when (get-file-buffer file)
              (propertize " [ouvert]" 'face 'success)))))

(defun markdown-smart-links--choose-heading (file)
  "Interactively choose a heading from FILE."
  (let ((headings (markdown-smart-links--extract-headings file)))
    (when headings
      (cdr (assoc (completing-read "Heading (optionnel): "
                                   (cons '("" . "") headings) nil nil)
                  headings)))))

(defun markdown-smart-links--get-link-at-point ()
  "Return plist with :text :url :start :end for markdown link at point, or nil."
  (save-excursion
    (let ((pos (point))
          (result nil))
      (when (markdown-link-p)
        (beginning-of-line)
        (while (and (not result)
                    (re-search-forward "\\[\\([^]]*\\)\\](\\([^)]*\\))" (line-end-position) t))
          (let ((link-start (match-beginning 0))
                (link-end (match-end 0))
                (text (match-string 1))
                (url (match-string 2)))
            (when (and (>= pos link-start) (<= pos link-end))
              (setq result (list :text (substring-no-properties text)
                                 :url (substring-no-properties url)
                                 :start link-start
                                 :end link-end)))))
        result))))

(with-eval-after-load 'markdown-mode
  (define-key markdown-mode-map (kbd "C-c C-l") #'markdown-smart-insert-link))

;; Paste clipboard image in markdown buffers (mirrors org-download-clipboard)
(defun markdown-paste-clipboard-image ()
  "Save clipboard image to images/ and insert markdown link."
  (interactive)
  (unless (buffer-file-name)
    (error "Buffer must be visiting a file. Save the buffer first."))
  (let* ((image-dir (if (boundp 'org-download-image-dir)
                        (expand-file-name org-download-image-dir
                                          (file-name-directory (buffer-file-name)))
                      (expand-file-name "images"
                                        (file-name-directory (buffer-file-name)))))
         (timestamp (if (boundp 'org-download-timestamp)
                        org-download-timestamp
                      "_%Y%m%d_%H%M%S"))
         (filename (format "screenshot%s.png" (format-time-string timestamp)))
         (filepath (expand-file-name filename image-dir)))
    (unless (file-exists-p image-dir)
      (make-directory image-dir t))
    (cond
     ((eq system-type 'darwin)
      (if (zerop (shell-command (format "pngpaste '%s'" filepath)))
          (message "Image saved: %s" filename)
        (error "Failed to save image. Is pngpaste installed?")))
     ((eq system-type 'gnu/linux)
      (if (zerop (shell-command (format "xclip -selection clipboard -t image/png -o > '%s'" filepath)))
          (message "Image saved: %s" filename)
        (error "Failed to save image. Is xclip installed?")))
     ((eq system-type 'windows-nt)
      (if (zerop (shell-command
                  (format "powershell -command \"Add-Type -AssemblyName System.Windows.Forms; $img = [System.Windows.Forms.Clipboard]::GetImage(); if ($img) { $img.Save('%s', [System.Drawing.Imaging.ImageFormat]::Png); 'Success' } else { exit 1 }\""
                          filepath)))
          (message "Image saved: %s" filename)
        (error "Failed to save image from clipboard")))
     (t (error "Unsupported operating system")))
    (insert (format "![Screenshot](%s)" (file-relative-name filepath)))
    (newline)))

;;; PHP
(use-package php-mode
  :ensure t
  :hook (php-mode . (lambda () (eglot-ensure) (flymake-mode 1)))
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(php-mode . ("intelephense" "--stdio"))))
  :bind (:map php-mode-map
              ("C-." . nil)))  ;; Unbind php-show-arglist

;;; Web (HTML, JS — no LSP)
(use-package web-mode :ensure t)

;;; Blade templates (web-mode + intelephense)
;; Derived mode so intelephense is scoped to blade files only,
;; leaving plain web-mode (HTML/JS) without LSP.
(define-derived-mode blade-mode web-mode "Blade"
  "Major mode for Laravel Blade templates (web-mode + intelephense).")

(add-to-list 'auto-mode-alist '("\\.blade\\.php\\'" . blade-mode))

(add-hook 'blade-mode-hook (lambda () (eglot-ensure) (flymake-mode 1)))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(blade-mode . ("intelephense" "--stdio"))))

;;; C#
(use-package csharp-mode
  :hook (csharp-mode . eglot-ensure)
  :hook ((csharp-mode . (lambda ()
                          (when (project-current)
                            (setq-local compile-command "dotnet build")
                            (setq-local project-run-command
                                        (csharp-detect-project-command 'run))
                            (setq-local project-test-command
                                        (csharp-detect-project-command 'test))))))
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(csharp-mode . ("omnisharp" "-lsp"))))

  (defun csharp-detect-project-command (command-type)
    "Detect C# project command, handling .csproj in subdirectories."
    (let ((root (project-root (project-current))))
      (cond
       ((directory-files root nil "\\.csproj$")
        (format "dotnet %s" command-type))
       ((cl-some (lambda (subdir)
                   (when (and (file-directory-p (expand-file-name subdir root))
                              (not (string-prefix-p "." subdir))
                              (directory-files (expand-file-name subdir root) nil "\\.csproj$"))
                     subdir))
                 (directory-files root nil nil t))
        (format "dotnet %s --project %s" command-type
                (cl-some (lambda (subdir)
                           (when (and (file-directory-p (expand-file-name subdir root))
                                      (not (string-prefix-p "." subdir))
                                      (directory-files (expand-file-name subdir root) nil "\\.csproj$"))
                             subdir))
                         (directory-files root nil nil t))))
       (t (format "dotnet %s" command-type))))))

;;; PowerShell
(use-package powershell
  :ensure t
  :hook (powershell-mode . (lambda () (eglot-ensure) (flymake-mode 1))))

;;; Go
(use-package go-mode
  :ensure t
  :hook (go-mode . (lambda () (eglot-ensure) (flymake-mode 1))))

;;; Graphviz
(use-package graphviz-dot-mode
  :ensure t
  :config
  (setq graphviz-dot-indent-width 4))

;;;; TODO rust-mode
;; (use-package rust-mode :ensure t
;;   :hook (rust-mode . (lambda () (eglot-ensure) (flymake-mode 1))))

;;;; TODO dap-mode
;; (use-package dap-mode
;;   :config
;;   (require 'dap-lldb)    ; Rust, C++
;;   (require 'dap-python)  ; Python
;;   (require 'dap-node)    ; JavaScript/Node.js
;;   (require 'dap-go)      ; Go
;;   (require 'dap-php)     ; PHP
;;   (dap-auto-configure-mode))

;;;; TODO vterm / eat
;; Note: scoop emacs 30.x is built without --with-modules, so vterm won't load.
;; Use eat instead (pure Elisp, no native module needed):
;; (use-package eat :ensure t)
;; Then: lazygit via (eat-other-window) → lazygit
;;       fzf    via (eat-other-window) → fzf
;;       See also: dirvish as dired replacement


;;; Tools
;; Biome: weather data from Open-Meteo API
(use-package biome :ensure t
  :config
  (setq biome-query-coords
        '(("Nyon, Suisse"      46.37962 6.25126)
          ("Dullive, Suisse"   46.42153 6.30486)
          ("Lac de Joux, Suisse" 46.62324 6.26139)))

  (add-to-list 'biome-presets-alist
               '("nyon" :normal
                 ((:name . "MeteoFrance") (:group . "hourly")
                  (:params ("wind_speed_unit" . "kn")
                           ("longitude" . 6.25126) ("latitude" . 46.37962)
                           ("forecast_days" . 5)
                           ("hourly" "terrestrial_radiation_instant" "cloud_cover" "rain"
                            "apparent_temperature" "wind_direction_10m"
                            "wind_gusts_10m" "wind_speed_10m")))))

  (add-to-list 'biome-presets-alist
               '("dullive" :normal
                 ((:name . "MeteoFrance") (:group . "hourly")
                  (:params ("wind_speed_unit" . "kn")
                           ("longitude" . 6.30486) ("latitude" . 46.42153)
                           ("forecast_days" . 5)
                           ("hourly" "terrestrial_radiation_instant" "cloud_cover" "rain"
                            "apparent_temperature" "wind_direction_10m"
                            "wind_gusts_10m" "wind_speed_10m")))))

  (add-to-list 'biome-presets-alist
               '("lac de joux" :normal
                 ((:name . "MeteoFrance") (:group . "hourly")
                  (:params ("wind_speed_unit" . "kn")
                           ("longitude" . 6.26139) ("latitude" . 46.62324)
                           ("forecast_days" . 5)
                           ("hourly" "terrestrial_radiation_instant" "cloud_cover" "rain"
                            "apparent_temperature" "wind_direction_10m"
                            "wind_gusts_10m" "wind_speed_10m"))))))

;; Wakatime: coding time tracking — deferred until after init
(use-package wakatime-mode
  :ensure t
  :init
  (when (eq system-type 'windows-nt)
    (setq wakatime-cli-path "C:\\ws\\apps\\scoop\\apps\\python\\current\\Scripts\\wakatime.exe"))
  :hook (after-init . global-wakatime-mode))

;; drag-stuff: move lines/regions with M-arrow keys
(use-package drag-stuff
  :ensure t
  :config
  (drag-stuff-global-mode 1)
  (drag-stuff-define-keys)
  :hook
  (org-mode      . (lambda () (drag-stuff-mode -1)))
  (markdown-mode . (lambda () (drag-stuff-mode -1))))

;; edit-indirect: edit a code fragment in its own buffer
(use-package edit-indirect
  :ensure t
  :commands (edit-indirect-region))

;; recentf: track recently opened files
(recentf-mode 1)
(setq recentf-max-menu-items 64)

;; Desktop: save/restore session manually (desktop-save / desktop-read)
(require 'desktop)
(setq desktop-globals-to-save
      (append '(file-name-history
                extended-command-history
                query-replace-history
                shell-command-history)
              desktop-globals-to-save))
;; (desktop-save-mode 1)  ;; uncomment to auto-save/restore sessions


;;; Performance (measured 2026-09, see also early-init.el and ;;; Git)
;; Redisplay: skip fontifying while keys are held / auto-repeat, and scroll
;; without fontifying the text scrolled past (it catches up after).
(setq redisplay-skip-fontification-on-input t
      fast-but-imprecise-scrolling t)
;; Left-to-right text only: redisplay skips the bidi paragraph-direction
;; scan and bracket-pair algorithm. Cost: Arabic/Hebrew would render wrong.
(setq-default bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)
;; Read subprocess output in 1MB chunks instead of 64KB: large language
;; server replies (completion, diagnostics) arrive in fewer passes (eglot's
;; own recommendation).
(setq read-process-output-max (* 1024 1024))

;; VC state after the frame shows. `vc-refresh-state' in `find-file-hook'
;; runs 4 git processes: ~0.35s of every file open inside a repo (was
;; ~0.9s with Impero injecting, see ;;; Git). Deferred to 1s of idle: the
;; file shows at once (~40ms), the branch/state appears in the mode line
;; a moment later (mood-line advises `vc-refresh-state', so it follows).
;; 1s > the 0.5s frame reveal, else the git calls would freeze it.
(defun my/vc-refresh-buffer (buf)
  (when (buffer-live-p buf)
    (with-current-buffer buf (vc-refresh-state))))
(defun my/vc-refresh-deferred ()
  (run-with-idle-timer 1 nil #'my/vc-refresh-buffer (current-buffer)))
(remove-hook 'find-file-hook #'vc-refresh-state)
(add-hook 'find-file-hook #'my/vc-refresh-deferred)

;;; File watches (w32notify) across standby/resume
;; After resume, Windows may cancel pending directory watches (esp. OneDrive
;; or network folders): the w32notify thread dies, and if no `stopped'
;; event gets through the dead watch stays registered. They pile up over
;; several resumes until new watches (eglot, treemacs) fail with
;; "Cannot watch file ...". Failures are logged to find the real culprit,
;; and dead watches are swept when a resume is detected.
(require 'filenotify)

(defvar my/filewatch-log (expand-file-name "filewatch-errors.log" user-emacs-directory)
  "Where failed `file-notify-add-watch' calls and sweeps are logged.")

(defun my/filewatch--log (fmt &rest args)
  (write-region (concat (format-time-string "%F %T ") (apply #'format fmt args) "\n")
                nil my/filewatch-log 'append 'silent))

(defun my/filewatch--callers ()
  "Functions that called `file-notify-add-watch', innermost first (to spot
the package)."
  (let (names seen)
    (mapbacktrace (lambda (_evald fun _args _flags)
                    (cond ((eq fun 'file-notify-add-watch) (setq seen t))
                          ((and seen (symbolp fun) (< (length names) 12)
                                (not (special-form-p fun)) (not (macrop fun)))
                           (push fun names)))))
    (mapconcat #'symbol-name (nreverse names) " < ")))

(defun my/filewatch--log-failure (orig file flags callback)
  "Log failed watches, then re-signal the error unchanged."
  (condition-case err
      (funcall orig file flags callback)
    (error
     (my/filewatch--log "add-watch FAILED %s: %S (live watches: %d)\n    stack: %s"
                        file err (hash-table-count file-notify-descriptors)
                        (my/filewatch--callers))
     (signal (car err) (cdr err)))))
(advice-add 'file-notify-add-watch :around #'my/filewatch--log-failure)

(defun my/filewatch-sweep ()
  "Remove file watches whose backend is gone; their owners get a `stopped'
event and re-watch or fall back to polling."
  (interactive)
  (let ((dead 0))
    (dolist (desc (hash-table-keys file-notify-descriptors))
      (unless (file-notify-valid-p desc)
        (setq dead (1+ dead))
        (file-notify-rm-watch desc)))
    (when (> dead 0)
      (my/filewatch--log "sweep: removed %d dead watch(es), %d live"
                         dead (hash-table-count file-notify-descriptors)))
    (when (called-interactively-p 'interactive)
      (message "Removed %d dead file watch(es), %d live"
               dead (hash-table-count file-notify-descriptors)))
    dead))

;; Emacs gets no resume event on Windows, but focus always comes back after
;; one: `my/on-focus-change' sweeps (cheap, few watches left) instead of a
;; timer polling for gaps.

;;; Project
(use-package project
  :config
  ;; Detect project roots by marker files when no VCS is found.
  ;; Cached per directory: mood-line's project segment calls project-current
  ;; on every mode-line redisplay, and an uncached lookup walks ~30 markers
  ;; up the whole tree (some with directory-files) = 60-90ms per redisplay
  ;; outside a VC repo (measured with the profiler; made frame animations
  ;; and typing stutter).
  (defvar my/project-markers-cache (make-hash-table :test #'equal)
    "DIR -> (TIME . RESULT) cache for `project-find-by-markers'.")
  (defvar my/project-markers-cache-ttl 10
    "Seconds a cached `project-find-by-markers' result stays valid.")

  (defun project-find-by-markers (dir)
    "Cached `project-find-by-markers--uncached', see `my/project-markers-cache'."
    (let* ((key (expand-file-name dir))
           (hit (gethash key my/project-markers-cache)))
      (if (and hit (< (- (float-time) (car hit)) my/project-markers-cache-ttl))
          (cdr hit)
        (let ((res (project-find-by-markers--uncached dir)))
          (puthash key (cons (float-time) res) my/project-markers-cache)
          res))))

  (defun project-find-by-markers--uncached (dir)
    "Find project root by looking for marker files.
Only activates if no VC project (.git/.hg/.svn) is already detected."
    (unless (or (locate-dominating-file dir ".git")
                (locate-dominating-file dir ".hg")
                (locate-dominating-file dir ".svn"))
      (let ((markers '(;; .NET
                       ".sln" ".csproj" ".fsproj" ".vbproj"
                       ;; JavaScript/TypeScript
                       "package.json" "tsconfig.json"
                       ;; Rust
                       "Cargo.toml"
                       ;; Go
                       "go.mod"
                       ;; Java/JVM
                       "pom.xml" "build.gradle" "build.gradle.kts"
                       ;; PHP
                       "composer.json" "artisan" "symfony.lock"
                       ;; PowerShell
                       ".psd1" ".psm1" "PSScriptAnalyzerSettings.psd1"
                       ;; Python
                       "requirements.txt" "Pipfile" "pyproject.toml" "setup.py"
                       ;; Ruby
                       "Gemfile" "Rakefile"
                       ;; Elixir
                       "mix.exs"
                       ;; Clojure
                       "project.clj" "deps.edn")))
        (let ((found-root
               (cl-loop for pattern in markers
                        for root = (cond
                                    ((and (string-match "^\\.[^./]+$" pattern)
                                          (not (member pattern '(".git" ".hg" ".svn"))))
                                     (locate-dominating-file
                                      dir
                                      (lambda (parent)
                                        (when (and parent (file-directory-p parent))
                                          (directory-files parent nil
                                                           (concat ".*" (regexp-quote pattern) "$"))))))
                                    (t
                                     (locate-dominating-file dir pattern)))
                        when (and root (stringp root) (file-directory-p root))
                        return (file-name-as-directory root))))
          (when found-root
            (cons 'transient found-root))))))

  ;; Add after native VC detectors (priority 90)
  (add-hook 'project-find-functions #'project-find-by-markers 90)

  ;; Default run commands by major mode
  ;; Override per-project with .dir-locals.el:
  ;;   ((php-mode . ((project-run-command . "php artisan serve"))))
  (setq project-run-commands
        '((csharp-mode        . "dotnet run")
          (php-mode           . "php index.php")
          (web-mode           . "php index.php")
          (powershell-mode    . "pwsh ./main.ps1")
          (javascript-mode    . "npm start")
          (js-mode            . "npm start")
          (js-ts-mode         . "npm start")
          (typescript-mode    . "npm start")
          (typescript-ts-mode . "npm start")
          (rust-mode          . "cargo run")
          (rust-ts-mode       . "cargo run")
          (go-mode            . "go run .")
          (go-ts-mode         . "go run .")
          (java-mode          . "mvn exec:java")
          (kotlin-mode        . "gradle run")
          (python-mode        . "python main.py")
          (python-ts-mode     . "python main.py")))

  (defun project-execute-command (command-type &optional prompt-user)
    "Execute project command of COMMAND-TYPE ('run or 'test).
If PROMPT-USER is non-nil, let user edit the command."
    (if-let ((project (project-current)))
        (let* ((default-directory (project-root project))
               (var-name (intern (format "project-%s-command" command-type)))
               (suggested-command (or (when (boundp var-name) (symbol-value var-name))
                                      (cdr (assq major-mode
                                                 (if (eq command-type 'run)
                                                     project-run-commands
                                                   project-test-commands)))
                                      ""))
               (command (if prompt-user
                            (read-string (format "%s command: "
                                                 (capitalize (symbol-name command-type)))
                                         suggested-command)
                          (or suggested-command
                              (user-error "Don't know how to %s projects for %s"
                                          command-type major-mode)))))
          (compile command))
      (user-error "Not in a project")))

  (defun project-run ()
    "Run project with appropriate command."
    (interactive)
    (project-execute-command 'run))

  (defun project-run-with-command ()
    "Run project with user-specified command."
    (interactive)
    (project-execute-command 'run t))

  (defun project-test ()
    "Test project with appropriate command."
    (interactive)
    (project-execute-command 'test))

  (defun project-test-with-command ()
    "Test project with user-specified command."
    (interactive)
    (project-execute-command 'test t))

  (define-key project-prefix-map "t" #'project-run)
  (define-key project-prefix-map "T" #'project-test))


;;; Custom Functions

(defun my/open-with-totalcmd (path)
  "Open PATH with Total Commander using tc.bat.
PATH can be a file or directory."
  (interactive "Open with Total Commander: ")
  (let ((full-path (expand-file-name path)))
    (start-process "totalcmd" nil "tc" full-path)))

(defun guit ()
  "Start preferred git GUI in project root."
  (interactive)
  (let ((project-root (or (when-let ((project (project-current)))
                            (project-root project))
                          default-directory)))
    (start-process "sublime-merge" nil "vcs.cmd" project-root)))

(defvar my/frame-reveal-duration 0.5
  "Seconds for the reveal of a newly shown frame; 0 disables it.")
(defvar my/frame-reveal-rise 40
  "Pixels below its final place a newly shown frame starts from.")
(defvar my/frame-reveal-bounce 3
  "Half-oscillations of the settling bob (1 = no overshoot, 3 = one bob).")
(defvar my/frame-reveal-damping 6
  "How fast the bob dies out; higher = stiffer, less liquid.")
(defvar my/frame-reveal-fade 0.6
  "Fraction of the duration spent fading in.")

;; A GC here costs ~80ms (big heap, default threshold): long enough to show
;; as a hitch mid-animation, so GC is deferred while any reveal runs.
(defvar my/frame-reveal--running 0)
(defvar my/frame-reveal--saved-gc nil)

(defun my/frame-reveal--gc-hold (on)
  "Defer GC while reveals run (ON non-nil = one more running, nil = one less)."
  (if on
      (progn
        (when (= my/frame-reveal--running 0)
          (setq my/frame-reveal--saved-gc gc-cons-threshold
                gc-cons-threshold (* 256 1024 1024)))
        (setq my/frame-reveal--running (1+ my/frame-reveal--running)))
    (setq my/frame-reveal--running (max 0 (1- my/frame-reveal--running)))
    (when (and (= my/frame-reveal--running 0) my/frame-reveal--saved-gc)
      (setq gc-cons-threshold my/frame-reveal--saved-gc
            my/frame-reveal--saved-gc nil))))

(defun my/frame-reveal--tick (state)
  "Advance a `my/frame-reveal' animation.
STATE is [FRAME X Y ORIG-ALPHA START], START set on the first tick (this
file is not lexical-binding, so state travels as a vector, no closures)."
  (let ((frame (aref state 0)))
    (if (not (frame-live-p frame))
        (my/frame-reveal--gc-hold nil)
      ;; Clock starts at the first tick, not at the reveal call (find-file
      ;; runs in between), and only after the frame's first paint, forced
      ;; here while still invisible: it costs ~130ms and would otherwise
      ;; swallow the whole rise.
      (unless (aref state 4)
        (redisplay t)
        (aset state 4 (float-time)))
      (let* ((p (min 1.0 (/ (- (float-time) (aref state 4)) my/frame-reveal-duration)))
             (f (min 1.0 (/ p my/frame-reveal-fade)))
             ;; damped spring: starts RISE px below, overshoots, settles
             (offset (* my/frame-reveal-rise
                        (exp (- (* my/frame-reveal-damping p)))
                        (cos (* float-pi my/frame-reveal-bounce p)))))
        (if (< p 1.0)
            (progn
              (set-frame-position frame (aref state 1) (+ (aref state 2) (round offset)))
              (let ((frame-alpha-lower-limit 0)) ; see `my/frame-reveal'
                (set-frame-parameter frame 'alpha (round (* 100 (- 1 (expt (- 1 f) 3))))))
              ;; one-shot, re-armed each tick: a late tick is simply late,
              ;; no burst of catch-up repeats like a repeating timer. 8ms
              ;; asked ~ one tick per Windows clock slice (~15ms) in practice.
              (run-with-timer 0.008 nil #'my/frame-reveal--tick state))
          (set-frame-position frame (aref state 1) (aref state 2))
          (set-frame-parameter frame 'alpha (aref state 3))
          (my/frame-reveal--gc-hold nil))))))

(defun my/frame-reveal (frame)
  "Show FRAME surfacing like from water: it fades in while rising,
overshoots slightly and settles with a damped bob.
Already-visible frames are just shown. Progress is time-based, so a busy
Emacs skips frames instead of stretching the animation."
  (if (or (frame-visible-p frame) (<= my/frame-reveal-duration 0))
      (make-frame-visible frame)
    (let* ((pos (frame-position frame))
           (state (vector frame (car pos) (cdr pos)
                          (frame-parameter frame 'alpha) nil)))
      ;; frame-alpha-lower-limit (default 20) silently raises alpha 0 to
      ;; 20% opacity: the frame then shows as a pale white window during
      ;; its first paint. Measured with GetLayeredWindowAttributes: 51/255.
      (let ((frame-alpha-lower-limit 0))
        (set-frame-parameter frame 'alpha 0))
      (set-frame-position frame (car pos) (+ (cdr pos) my/frame-reveal-rise))
      (make-frame-visible frame)
      (my/frame-reveal--gc-hold t)
      (run-with-timer 0 nil #'my/frame-reveal--tick state))))

(defun my/window-showing-file (file)
  "A window showing FILE (or a dired of it) on a visible or iconified frame.
Prefers a window that is its frame's selected window."
  (let* ((buf (if (file-directory-p file)
                  (and (fboundp 'dired-buffers-for-dir)
                       (car (dired-buffers-for-dir (expand-file-name file))))
                (find-buffer-visiting file)))
         (wins (and buf (get-buffer-window-list buf nil 0))))
    (or (seq-find (lambda (w) (eq w (frame-selected-window (window-frame w)))) wins)
        (car wins))))

(defun my/delete-frame-if-live (frame)
  (when (frame-live-p frame) (delete-frame frame)))

(defun my/emacs-frame (file-or-command &optional frame-name create-new-frame wait)
  "Open FILE-OR-COMMAND in a frame named FRAME-NAME (entry point of ed.exe).
If FILE-OR-COMMAND starts with '(', evaluate it as an Emacs command.
WAIT, if non-nil, is a path to a sentinel file deleted when frame closes,
allowing external processes to block until done.

Frame choice, first match wins:
1. a file already shown in some frame: bring that frame back (even with
   CREATE-NEW-FRAME; `C-x 5 2' still gives a second frame on it);
2. a frame named FRAME-NAME, unless CREATE-NEW-FRAME;
3. the fresh invisible frame emacsclient -c -F \\='((visibility . nil))
   handed to this connection (ed.exe always passes -c: without it
   emacsclient's frame-type auto-detection failed after resume);
4. a new frame.
An unused -c frame is deleted, otherwise it lingers invisible forever."
  (let* ((entry-frame (selected-frame))
         (client-frame (and (frame-parameter entry-frame 'client)
                            (not (frame-visible-p entry-frame))
                            entry-frame))
         (file-win (unless (string-prefix-p "(" file-or-command)
                     (my/window-showing-file file-or-command)))
         (named (and frame-name (not create-new-frame)
                     (seq-find (lambda (f)
                                 (and (not (eq f client-frame))
                                      (string= (frame-parameter f 'name) frame-name)))
                               (frame-list))))
         (frame (cond (file-win (window-frame file-win))
                      (named named)
                      (client-frame client-frame)
                      (t (make-frame-on-display "w32" '((visibility . nil)))))))
    (when (and frame-name (not file-win) (not named))
      (set-frame-parameter frame 'name frame-name))
    (when (and client-frame (not (eq frame client-frame)))
      ;; after this request returns: deleting the connection's own frame
      ;; mid-request would drop the client before its reply
      (run-at-time 0 nil #'my/delete-frame-if-live client-frame))
    (my/frame-reveal frame)
    (raise-frame frame)
    (if (fboundp 'w32-focus-frame)
        (w32-focus-frame frame)
      (select-frame-set-input-focus frame))
    (select-frame frame)
    (when file-win (select-window file-win))
    (if (string-prefix-p "(" file-or-command)
        (eval (read file-or-command))
      (find-file file-or-command))
    (when wait
      (let* ((target-frame frame)
             (sentinel wait)
             (sym (make-symbol "my/frame-sentinel-hook")))
        (fset sym
              `(lambda (f)
                 (when (eq f ',target-frame)
                   (ignore-errors (delete-file ,sentinel)))))
        (remove-hook 'delete-frame-functions sym)
        (add-hook 'delete-frame-functions sym)))))

;; Dired: filter by date range using gfind
(defun dired-filter-by-date-range (start-date end-date)
  "Show only files modified between START-DATE and END-DATE in dired."
  (interactive
   (list (read-string "Start date (YYYY-MM-DD): ")
         (read-string "End date (YYYY-MM-DD): ")))
  (let ((cmd (format "%s %s -type f -newermt \"%s\" ! -newermt \"%s\" | sort"
                     find-program default-directory start-date end-date)))
    (dired-other-window (concat "files from " start-date " to " end-date))
    (dired-mode)
    (setq-local dired-actual-switches cmd)
    (setq-local mode-line-process (concat " [" cmd "]"))
    (dired-readin)))

(defun my/clean-buffers ()
  "Kill all buffers except *scratch*, *Messages*, and special buffers."
  (interactive)
  (when (yes-or-no-p "Kill all buffers except essential ones? ")
    (let ((keep-buffers '("*scratch*" "*Messages*" "*dashboard*")))
      (dolist (buf (buffer-list))
        (let ((buf-name (buffer-name buf)))
          (unless (or (member buf-name keep-buffers)
                      (string-prefix-p " " buf-name))
            (kill-buffer buf)))))
    (switch-to-buffer "*scratch*")))

(defun my/toggle-org-fringe-arrows ()
  "Toggle fringe continuation arrows in org-mode buffer."
  (interactive)
  (if (and (derived-mode-p 'org-mode)
           (assq 'continuation fringe-indicator-alist))
      (progn
        (setq-local fringe-indicator-alist
                    (assq-delete-all 'continuation fringe-indicator-alist))
        (message "Org fringe arrows disabled"))
    (if (derived-mode-p 'org-mode)
        (progn
          (setq-local fringe-indicator-alist
                      (cons '(continuation right-arrow left-arrow)
                            fringe-indicator-alist))
          (message "Org fringe arrows enabled"))
      (message "Not in org-mode buffer"))))


;;; Elpaca Manager — version columns

(defvar my/elpaca-version-cache (make-hash-table :test 'eq)
  "Cache: package-id → (current-ver upstream-ver commit-count).")

(defvar my/elpaca--git-last-error nil
  "First line of the last failed `my/elpaca--git' call (stderr), or nil.")

(defun my/elpaca--git (repo &rest args)
  "Run git in REPO with ARGS. Return trimmed output or nil on failure.
On failure, `my/elpaca--git-last-error' holds the reason."
  (let ((default-directory repo))
    (with-temp-buffer
      (let ((status (apply #'call-process "git" nil t nil args))
            (out (string-trim (buffer-string))))
        (if (eq status 0)
            (progn (setq my/elpaca--git-last-error nil) out)
          (setq my/elpaca--git-last-error
                (let ((line (car (split-string out "\n" t))))
                  (if (and line (not (string-empty-p line)))
                      (replace-regexp-in-string "\\`fatal: " "" line)
                    (format "git exit %s" status))))
          nil)))))

(defun my/elpaca--upstream-latest-tag (e)
  "Return latest version tag merged into @{upstream} for E.
Uses same regexp as `elpaca-git-latest-tag'."
  (let* ((repo   (elpaca<-source-dir e))
         (recipe (elpaca<-recipe e))
         (regexp (or (plist-get recipe :version-regexp) elpaca-git--tag-regexp))
         (out    (my/elpaca--git repo "tag" "--sort=-creatordate" "--merged" "@{upstream}")))
    (when out
      (cl-loop for tag in (split-string out "\n" t)
               when (string-match regexp tag)
               return (or (match-string 1 tag) (match-string 0 tag))))))

(defun my/elpaca-refresh-versions ()
  "Populate version cache for all installed elpaca packages.
Run after `elpaca-fetch-all'. Bound to C in elpaca-manager."
  (interactive)
  (clrhash my/elpaca-version-cache)
  (dolist (item (elpaca--queued))
    (when-let* ((e    (cdr item))
                (repo (elpaca<-source-dir e))
                ((file-directory-p (expand-file-name ".git" repo))))
      (let* ((cur (ignore-errors (or (elpaca--declared-version e) (elpaca-git-latest-tag e))))
             (up  (ignore-errors (my/elpaca--upstream-latest-tag e)))
             (cnt (my/elpaca--git repo "rev-list" "HEAD..@{upstream}" "--count")))
        ;; Third slot: count string, or (err . reason) when git failed.
        (puthash (car item)
                 (list cur up (or cnt (cons 'err (or my/elpaca--git-last-error "git failed"))))
                 my/elpaca-version-cache))))
  (when-let* ((buf (get-buffer elpaca-manager-buffer)))
    (with-current-buffer buf (elpaca-ui-search-refresh)))
  (message "elpaca: versions refreshed (%d packages)" (hash-table-count my/elpaca-version-cache)))

(defun my/elpaca-update-all ()
  "Refresh menus, fetch all repos, then refresh the version columns.
Stale menus miss new dependencies (e.g. cond-let): run this before updating."
  (interactive)
  (elpaca-update-menus)
  (letrec ((refresh (lambda ()
                      (remove-hook 'elpaca-post-queue-hook refresh)
                      (my/elpaca-refresh-versions))))
    (add-hook 'elpaca-post-queue-hook refresh)
    (elpaca-fetch-all)))

(with-eval-after-load 'elpaca-manager

  (define-advice elpaca-manager-mode (:after () my/add-version-columns)
    "Add Ver. and New columns to elpaca-manager."
    (setq tabulated-list-format
          (vconcat tabulated-list-format [("Ver." 12 t) ("New" 36 nil)]))
    (tabulated-list-init-header))

  (define-advice elpaca-manager--entries (:filter-return (entries) my/add-version-data)
    "Inject version data into each entry row."
    (mapcar
     (lambda (entry)
       (let* ((id  (caar entry))
              (inf (gethash id my/elpaca-version-cache))
              (cur (or (nth 0 inf) ""))
              (up  (or (nth 1 inf) ""))
              (raw (nth 2 inf))
              (cnt (if (stringp raw) (string-to-number raw) 0))
              (new (cond
                    ((consp raw)
                     (propertize (format "? %s" (cdr raw)) 'face 'error
                                 'help-echo (cdr raw)))
                    ((= cnt 0) "")
                    ((and (not (string-empty-p up))
                          (not (string-empty-p cur))
                          ;; only a real bump if upstream tag is strictly newer
                          (ignore-errors (version< cur up)))
                     ;; tag différent = vrai bump de version
                     (propertize (format "! %s (+%d)" up cnt) 'face 'error))
                    (t
                     ;; même tag, commits supplémentaires
                     (propertize (format "(+%d)" cnt) 'face 'warning)))))
         (list (car entry) (vconcat (cadr entry) (vector cur new)))))
     entries))

  ;; C = rafraîchir les versions (peuple les colonnes Ver. et New)
  (define-key elpaca-ui-mode-map (kbd "C") #'my/elpaca-refresh-versions))

;;; Imenu
;; Make ;;; Section headers navigable via M-g i in init.el
(add-hook 'emacs-lisp-mode-hook
          (lambda ()
            (setq-local imenu-generic-expression
                        (append imenu-generic-expression
                                '(("Sections" "^;;; \\(.*\\)$" 1))))))

;; Enable hl-line in dired
;;(global-hl-line-mode 1)

;; Enable upcase/downcase region commands
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)


;;; Custom
(custom-set-variables
 '(ignored-local-variable-values '((org-imenu-depth . 5)))
 '(safe-local-variable-values '((org-imenu-depth . 10) (org-imenu-depth . 4))))
(custom-set-faces)
(put 'narrow-to-region 'disabled nil)
