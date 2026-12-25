;; init-version-control.el --- -*- lexical-binding: t; -*-

;;; Version Control
(use-package vc
  :ensure nil
  :custom (vc-follow-symlinks t))

;;; Tansient
(use-package transient)

;;; Magit-Section
;; Workaround: magit-section shares the magit repo but elpaca can't find
;; the main file under lisp/ automatically.
(use-package magit-section
  :ensure (:host github :repo "magit/magit"
                  :main "lisp/magit-section.el"
                  :files ("lisp/magit-section.el"
                          "lisp/magit-section-pkg.el"
                          "docs/magit-section.texi")))

;;; Magit
;; Git porcelain inside Emacs
(use-package magit
  :after (general transient)
  :commands (magit-status magit-blame)
  :hook (magit-status-mode . (lambda () (toggle-truncate-lines)))
  :custom
  (magit-diff-refine-hunk t)
  (magit-save-repository-buffers 'dontask)
  ;; TODO Not sure of impact of `magit-auto-revert-mode' on large repo
  (magit-auto-revert-mode t)
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1)
  :init
;;;; Worktrees section
  ;; Measured (magit 4.7.1, git 2.54): +1 git call (~20ms) per refresh when a
  ;; repo has no extra worktrees, ~22ms per live worktree otherwise (51 → +1s).
  ;; Opt a heavy repo out via .dir-locals.el (the hook itself is a risky
  ;; local variable, so toggle this instead):
  ;;   ((magit-status-mode . ((lgreen/magit-status-show-worktrees . nil))))
  (defcustom lgreen/magit-status-show-worktrees t
    "Non-nil means show the Worktrees section in `magit-status'."
    :type 'boolean
    :safe #'booleanp
    :group 'magit-status)

  (defun lgreen/magit-insert-worktrees ()
    "Insert `magit-insert-worktrees' unless disabled for this repo."
    (when lgreen/magit-status-show-worktrees
      (magit-insert-worktrees)))
;;;; Keymaps
  (lgreen/leader-define-key
    "g g" '(magit-status :wk "status")
    "g b" '(magit-blame :wk "blame"))
  :config
  (magit-add-section-hook 'magit-status-sections-hook
                          #'lgreen/magit-insert-worktrees
                          'magit-insert-status-headers t))

;;; Magit-Todos
;; There is always more todo
(use-package magit-todos
  :after magit
  :unless (eq system-type 'windows-nt)
  :commands magit-todos-mode
  :custom
  (magit-todos-exclude-globs '(".git/" "*.min.js" "*.log" "node_modules/*"))
  :hook (magit-mode . magit-todos-mode))

;;; Diff-Hl
;; Show uncommitted changes in the left fringe. Left: a VC mark is the line's
;; state, read before its text (diagnostics go right, see Flymake in
;; init-prog-modes.el). Fringe, not margin: olivetti owns the window margins,
;; so margin marks (git-gutter) were drawn into a zero-width margin.
;; Uses built-in VC; nothing loads before a file is opened.
;; No global hooks (focus-in, after-save, window-configuration-change): those
;; made `select-safe-coding-system' prompt on .gpg files (dot-emacs d34bb2b).
(use-package diff-hl
  :commands (diff-hl-previous-hunk diff-hl-next-hunk diff-hl-revert-hunk
             diff-hl-stage-current-hunk diff-hl-show-hunk diff-hl-update)
  :hook (((prog-mode text-mode conf-mode) . lgreen/diff-hl-maybe-enable)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :custom
  (diff-hl-side 'left)
  ;; Live marks while typing, via an idle timer (not a hook)
  (diff-hl-flydiff-delay 0.5)
  ;; Leave `diff-hl-update-async' off (unlike Doom): with it on, a stale hunk
  ;; stayed drawn after a Magit commit (two overlapping updates, 2 of 2 runs)
  :init
  (defun lgreen/diff-hl-maybe-enable ()
    "Turn on `diff-hl-mode' in version-controlled file buffers, except .gpg.
Buffers with no file or no VC backend (*scratch*, org-roam's temp buffers,
var/bookmark-default.el read at startup) are skipped so they don't load
diff-hl before a real file is opened; `vc-backend' is cached, and Emacs
computes it on every visit anyway. Flydiff writes the buffer to a temp file
to diff it; for .gpg buffers that write asks for a coding system, and the
file on disk is ciphertext anyway. On a terminal frame diff-hl falls back
to the margin by itself (`diff-hl-fallback-to-margin')."
    (when (and buffer-file-name
               (not (and (bound-and-true-p epa-file-name-regexp)
                         (string-match-p epa-file-name-regexp
                                         buffer-file-name)))
               (vc-backend buffer-file-name))
      (diff-hl-mode 1)))
;;;; Keymaps
  (lgreen/leader-define-key
    "g p" '(diff-hl-previous-hunk :wk "previous hunk")
    "g n" '(diff-hl-next-hunk :wk "next hunk")
    "g r" '(diff-hl-revert-hunk :wk "revert hunk")
    "g s" '(diff-hl-stage-current-hunk :wk "stage hunk")
    "g h" '(diff-hl-show-hunk :wk "show hunk")
    "t g" '(diff-hl-mode :wk "toggle diff-hl")
    "t G" '(diff-hl-update :wk "refresh diff-hl"))
  :config
  (diff-hl-flydiff-mode 1)
;;;; Thin bar
  ;; A 3px solid bar at the outer edge of the 8px fringe instead of diff-hl's
  ;; full-width boxed bitmaps (Doom's vc-gutter +pretty style). Periodic
  ;; ('(center t)): one row repeats to fill any line height, so no redefinition
  ;; on text-scale or font change. Deletions keep diff-hl's own triangle.
  (defcustom lgreen/diff-hl-bar-width 3
    "Width in pixels of the diff-hl fringe bar."
    :type 'natnum
    :group 'diff-hl)
  (when (fboundp 'define-fringe-bitmap)
    (define-fringe-bitmap 'lgreen/diff-hl-bar
      (vector (ash (1- (ash 1 lgreen/diff-hl-bar-width))
                   (- 8 lgreen/diff-hl-bar-width)))
      1 8 '(center t)))
  (defun lgreen/diff-hl-fringe-bmp (type _pos)
    "Thin bar for inserts and changes; diff-hl's triangle for deletions."
    (if (eq type 'delete) 'diff-hl-bmp-delete 'lgreen/diff-hl-bar))
  (setq diff-hl-fringe-bmp-function #'lgreen/diff-hl-fringe-bmp
        diff-hl-draw-borders nil)
  ;; Bitmap pixels take the face foreground, the rest of the cell its
  ;; background: drop the backgrounds or the whole fringe cell fills in.
  (defun lgreen/diff-hl-clear-face-backgrounds (&rest _)
    "Make diff-hl faces' backgrounds unspecified, after any theme change."
    (dolist (face '(diff-hl-insert diff-hl-delete diff-hl-change))
      (set-face-attribute face nil :background 'unspecified)))
  (lgreen/diff-hl-clear-face-backgrounds)
  (add-hook 'enable-theme-functions #'lgreen/diff-hl-clear-face-backgrounds)
  ;; Refresh marks as soon as insert state ends, not only after the idle delay
  (with-eval-after-load 'evil
    (add-hook 'evil-insert-state-exit-hook #'diff-hl-flydiff-update)))

;;; Forge
;; The codesmith pounding the code into useful tools
(use-package forge
  :after magit
  :commands (forge-pull forge-list-pullreqs forge-list-issues)
  :custom
  (forge-add-default-bindings nil)  ; Add this line
  ;; Limit how many topics (PRs/issues) to fetch by default
  (forge-topic-list-limit '(60 . 0))
  ;; Only fetch notifications for repos you're watching
  (forge-owned-accounts '(("lambert-green_sfemu") ("LambertGreen")))
  :init
  ;; Keybindings for forge commands
  (lgreen/leader-define-key
    "g f " '(:ignore t :wk "Forge")
    "g f p" '(forge-pull :wk "pull")
    "g f l" '(forge-list-pullreqs :wk "list PRs")
    "g f i" '(forge-list-issues :wk "list issues"))
  :config
  ;; Map SSH aliases to GitHub
  (dolist (alias '("github.com-work" "github.com-personal"))
    (add-to-list 'forge-alist
                 `(,alias "api.github.com" "github.com" forge-github-repository))))

;;; _
(provide 'init-version-control)
