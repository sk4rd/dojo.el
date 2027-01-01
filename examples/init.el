;;; init.el --- Example Dojo configuration -*- lexical-binding: t; -*-

;; Clone both repositories into site-lisp under your Emacs directory.
(dolist (name '("clankers" "dojo"))
  (add-to-list 'load-path
               (expand-file-name (concat "site-lisp/" name) user-emacs-directory)))
(require 'dojo)
(dojo-bind-default-keys)

;; C-c k -a chooses the AI and remembers it.  Keep keys out of this file:
;; Clankers asks for them and can save them in your desktop keyring.

;; Optional: your own OpenAI-compatible server.
;; (clankers-define-provider 'my-server
;;   :url "http://127.0.0.1:9000/v1" :model "qwen2.5-coder:7b")
