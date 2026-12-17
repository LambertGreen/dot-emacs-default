;; init-utils.el --- -*- lexical-binding: t; -*-

;;; Tldr
;; When there is no time for man
(use-package tldr)

;;; Devdocs
;; RTFM
(use-package devdocs)

;;; Speed-Type
;; Pump up those wpm numbers
(use-package speed-type)

;;; Typit
;; Pump up those wpm numbers
(use-package typit)

;;; Keychain-Environment
;; Re-use environment variables: `SSH_AUTH_SOCK' `SSH_AGENT_PID' `GPG_AGENT'
(use-package keychain-environment
  :ensure (:host github :repo "LambertGreen/keychain-environment")
  :hook (after-init . keychain-refresh-environment))

;;; GPG
;; NOTE: Not sure if we need `pinentry' or just this config
(use-package epg
  :ensure nil
  :custom (epg-pinentry-mode 'loopback))

;;; Pinentry
;; Enter GPG passphrase via Emacs
(use-package pinentry
  :ensure (:host github :repo "emacsmirror/pinentry")
  :after (epg keychain-environment)
  :unless (eq system-type 'windows-nt)
  :hook (after-init . pinentry-start))

;;; Envrc
;; Automatically become a product of the environment
(use-package envrc
  :unless (eq system-type 'windows-nt)
  :defer 1
  :config
  (envrc-global-mode))

;;; EditorConfig
;; Follow the conventions of the repo
(use-package editorconfig
  ;; Return nil: a non-nil return from a `project-find-functions' member is taken
  ;; as the project, so `(editorconfig-mode 1)' => t made `project-current' return t
  ;; outside any repo, and the frame title's `project-root' then errored.
  :hook (project-find-functions . (lambda (_)
                                    (editorconfig-mode 1)
                                    nil))
  :config
  (add-to-list 'editorconfig-exclude-modes 'org-mode))

;;; World-Clock
(use-package emacs
  :ensure nil
  :custom
  (world-clock-time-format "%a %d %b %l:%M %p %Z")
  (world-clock-list '(("America/Los_Angeles" "Seattle")
                      ("UTC" "UTC")
                      ("Europe/Madrid" "Madrid")
                      ("Africa/Nairobi" "Cape Town")
                      ("Asia/Calcutta" "New Delhi")
                      ("Asia/Tokyo" "Tokyo"))))

;;; GNU Plot
(use-package gnuplot)

;;; Proced
;; Reach for this before `htop'/`btop'/etc.
(use-package proced
  :ensure nil
  :custom (proced-enable-color-flag t))

;;; PDF-Tools
;; Read PDFs in Emacs
(use-package pdf-tools
  :magic ("%PDF" . pdf-view-mode)
  :config
  (pdf-tools-install))

;;; Emacs Reader
;; NOTE Disabling this package as it does not yet support text selection/copy
;; Otherwise it has the potential to replase PDF Tools
(use-package reader
  :disabled t
  :ensure (:host codeberg :repo "divyaranjan/emacs-reader"
                    :files (:defaults "render-core.dylib")
                    :pre-build ("make" "all"))
  :magic ("%PDF" . reader-mode)
  :bind ((:map reader-mode-map
               ("j" . reader-scroll-down-or-next-page)
               ("k" . reader-scroll-up-or-prev-page))))

;;; Dictionary
;; Definite definitions
(use-package dictionary
  :ensure nil
  :custom (dictionary-server "dict.org")
  :init
  (lgreen/leader-define-key
    "x d" '(dictionary-lookup-definition :wk "lookup definition")))

;;; PCRE2el
;; Expressions without the Emacs escaping required
;; NOTE: Works well for regexp in Dired, but is impacting, normal `Evil' search
(use-package pcre2el
  :defer 1
  :disabled t
  :config (pcre-mode))

(use-package anki-editor
  :after org)

;;; _
(provide 'init-utils)
