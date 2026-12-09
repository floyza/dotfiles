;;; $DOOMDIR/config.el --- My private config -*- lexical-binding: t; -*-

(add-to-list 'load-path "~/.config/doom/libraries")

(require 's)
(require 'f)
(require 'google-c-style)

;;; Library of useful functions
(defun g/pp (&rest stuff)
  (pp stuff))

;;; Identification
;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets.
(setq user-full-name "Gavin Downard"
      user-mail-address "me@floyza.com")

(setq auth-sources '())
(auth-source-pass-enable)
(setq auth-source-pass-filename "~/.password-store")

(after! mu4e
  (setq send-mail-function    'smtpmail-send-it
        smtpmail-smtp-user "gavin.downard@runbox.com"
        smtpmail-smtp-server  "mail.runbox.com"
        smtpmail-stream-type  'starttls
        smtpmail-servers-requiring-authorization ".*" ; Ordinarily it attempts to connect without credentials before using credentials, but that breaks the whole thing, at least with runbox.
        smtpmail-smtp-service 587
        +mu4e-alert-bell-cmd nil))

(after! circe
  (set-irc-server! "irc.libera.chat"
    `(:tls t
      :port 6697
      :channels ("#emacs" "#haskell" "#nixos" "#crawl" "#magicjudges-rules" "#raku" "#wasp-os") ; #osdev
      :nick "floyza"
      :sasl-username "gdown"
      :sasl-password (lambda (&rest _) (+pass-get-secret "irc/libera.chat"))))
  (set-irc-server! "irc.rizon.net"
    `(:tls t
      :port 6697
      :nick "gdown"
      :sasl-username "gdown"
      :sasl-password (lambda (&rest _) (+pass-get-secret "irc/rizon.net"))))
  (set-irc-server! "irc.pine64.org"
    `(:tls t
      :port 6697
      :channels ("#pine64" "#pinetime" "#pinetime-dev")
      :nick "gdown")))

;;; Visible changes

;; Doom exposes five (optional) variables for controlling fonts in Doom. Here
;; are the three important ones:
;;
;; + `doom-font'
;; + `doom-variable-pitch-font'
;; + `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;;
;; They all accept either a font-spec, font string ("Input Mono-12"), or xlfd
;; font string. You generally only need these two:
;; (setq doom-font (font-spec :family "monospace" :size 12 :weight 'semi-light)
;;       doom-variable-pitch-font (font-spec :family "sans" :size 13))

(setq doom-font (font-spec :family "JetBrains Mono" :size 11.0 :weight 'normal))
(setq doom-gruvbox-dark-variant "hard")
(setq doom-theme 'doom-gruvbox)
(setq display-line-numbers-type t)

(setq next-error-message-highlight t
      read-minibuffer-restore-windows nil
      mouse-wheel-progressive-speed nil)

(after! tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

(after! projectile
  (setq projectile-track-known-projects-automatically t)
  (add-to-list 'projectile-globally-ignored-directories "zig-cache")
  (add-to-list 'projectile-globally-ignored-directories "zig-out")
  (add-to-list 'projectile-globally-ignored-directories "dist-newstyle")
  (add-to-list 'projectile-globally-ignored-directories ".stack-work"))

(after! dirvish
  (map! :map dirvish-mode-map
        :n "z" nil
        :n "a" #'dirvish-history-jump))

(after! evil
  (setq evil-move-cursor-back nil ; typing in insert mode -> ESC -> org-insert-link
        evil-move-beyond-eol t)
  ;; should this use add-advice instead of redefining it?
  (evil-define-motion evil-end-of-visual-line (count)
    "Move the cursor to the last character of the current screen line.
If COUNT is given, move COUNT - 1 screen lines downward first. This is
my override of this function to make it behave more consistently with
evil-move-beyond-eol."
    :type inclusive
    (end-of-visual-line count)
    (if (not evil-move-beyond-eol)
        (evil-move-cursor-back t))))

(after! evil-snipe
  ;; The obsolete evil-snipe-mode-map alias registers the local map on the
  ;; global mode too, bypassing evil-snipe-disabled-modes in Magit.
  (setq minor-mode-map-alist
        (assq-delete-all 'evil-snipe-mode minor-mode-map-alist)))

(after! view
  (map! :map view-mode-map :n "0" nil))

(map! :i "C-w" evil-window-map) ; YES!!!!!
(after! vterm
  (defun g/vterm-child ()
    (interactive)
    (+vterm--configure-project-root-and-display
     nil
     (lambda ()
       (if (s-match "^\\*doom:vterm-popup" (buffer-name))
           (let ((buffer-name
                  (generate-new-buffer-name (format "*doom:vterm-popup:%s-child*"
                                                    (if (bound-and-true-p persp-mode)
                                                        (safe-persp-name (get-current-persp))
                                                      "main")))))
             (while (window-right (selected-window)) (select-window (window-right (selected-window))))
             (split-window-horizontally)
             (balance-windows (window-parent))
             (message buffer-name)
             (vterm buffer-name))
         (error "Not in vterm buffer")))))
  (defun g/vterm-toggle ()
    "Toggles a terminal popup window at project root with its friends!

Returns the vterm buffer."
    (interactive)
    (+vterm--configure-project-root-and-display
     nil
     (lambda ()
       (let* ((buffer-name
               (format "*doom:vterm-popup:%s*"
                       (if (bound-and-true-p persp-mode)
                           (safe-persp-name (get-current-persp))
                         "main")))
              (friends (match-buffers (s-concat (s-chop-right 1 buffer-name) "-child*")))
              confirm-kill-processes
              current-prefix-arg)
         (if-let* ((win (get-buffer-window buffer-name)))
             (progn
               (seq-map (lambda (f) (delete-window (get-buffer-window f))) friends)
               (delete-window win))
           (let ((buffer (get-buffer-create buffer-name)))
             (with-current-buffer buffer
               (unless (eq major-mode 'vterm-mode)
                 (vterm-mode))
               (pop-to-buffer buffer)
               (seq-map (lambda (f)
                          (with-selected-window (split-window-horizontally nil win)
                            (switch-to-buffer f)))
                        friends)
               (if-let* ((parent (window-parent win)))
                   (balance-windows (parent))))))
         (get-buffer buffer-name)))))
  ;; (advice-add #'+vterm/toggle :override #'g/vterm-toggle)
  (map! :map vterm-mode-map :i "C-w" evil-window-map) ; YASSS!
  (map! :map vterm-mode-map "M-:" nil))
(map! :leader "C" #'calc-dispatch)

(map! :leader :desc "irc" "o i" #'=irc)

(map! :leader :n ":" #'pp-eval-expression)
(map! :leader :n ";" #'execute-extended-command)

(after! embark
  (keymap-set embark-symbol-map "h" #'helpful-symbol)
  (keymap-set embark-general-map "C-;" #'gptel-menu)
  (push 'embark--mark-target (alist-get 'gptel-menu embark-pre-action-hooks))
  (setq! embark-quit-after-action '((gptel-menu . nil) (t . t))))

(after! corfu
  (setq! corfu-preselect 'prompt))

(keymap-set minibuffer-mode-map "C-M-<backspace>" #'delete-minibuffer-contents)
(remove-hook 'doom-first-buffer-hook #'smartparens-global-mode)

;;; org-mode configuration

(setq org-directory "/home/gavin/docs/my/org/")
(defun evil-org-edit-src-exit ()
  "Call `org-edit-src-exit'."
  (interactive)
  (call-interactively #'org-edit-src-exit))
(after! org
  (setq org-blank-before-new-entry '((heading . nil)
                                     (plain-list-item . nil)))
  (setq org-capture-templates
        '(("t" "Todo [inbox]" entry
           (file+headline "inbox.org" "Inbox")
           "* TODO %?\n%a" :prepend t)
          ("T" "Tickler" entry
           (file "tickler.org")
           "* %^t %?\n%a" :prepend t)
          ("p" "Templates for projects")
          ("pt" "Project-local todo" entry
           (file+headline +org-capture-project-todo-file "Inbox")
           "* TODO %?\n%i\n%a" :prepend t)
          ("pn" "Project-local notes" entry
           (file+headline +org-capture-project-notes-file "Inbox")
           "* %U %?\n%i\n%a" :prepend t)
          ("pc" "Project-local changelog" entry
           (file+headline +org-capture-project-changelog-file "Unreleased")
           "* %U %?\n%i\n%a" :prepend t)
          ("o" "Centralized templates for projects")
          ("ot" "Project todo" entry #'+org-capture-central-project-todo-file "* TODO %?\n %i\n %a" :heading "Tasks" :prepend nil)
          ("on" "Project notes" entry #'+org-capture-central-project-notes-file "* %U %?\n %i\n %a" :heading "Notes" :prepend t)
          ("oc" "Project changelog" entry #'+org-capture-central-project-changelog-file "* %U %?\n %i\n %a" :heading "Changelog" :prepend t))))

;; remove missing symbols
(mapc (lambda (p) (cl-remf +ligatures-extra-symbols p)) '(:pipe))

(set-ligatures! 'haskell-mode
  :lambda "\\")

(map! :map doom-leader-notes-map
      :desc "Capture arbitrary date" "r d d" #'org-roam-dailies-capture-date
      :desc "Capture tomorrow"       "r d m" #'org-roam-dailies-capture-tomorrow
      :desc "Capture today"          "r d t" #'org-roam-dailies-capture-today
      :desc "Capture yesterday"      "r d y" #'org-roam-dailies-capture-yesterday
      :desc "Find arbitrary date"    "r d D" #'org-roam-dailies-goto-date
      :desc "Find tomorrow"          "r d M" #'org-roam-dailies-goto-tomorrow
      :desc "Find today"             "r d T" #'org-roam-dailies-goto-today
      :desc "Find yesterday"         "r d Y" #'org-roam-dailies-goto-yesterday)

(after! lsp-ui
  (setq! lsp-ui-sideline-show-code-actions t
         lsp-ui-doc-show-with-cursor t
         lsp-ui-doc-delay 0.2))

(after! lsp-clangd
  (setq lsp-clients-clangd-args
        '("-j=3"
          "--background-index"
          "--clang-tidy"
          "--completion-style=detailed"
          "--header-insertion=never"
          "--header-insertion-decorators=0"))
  (set-lsp-priority! 'clangd 2))

(after! scheme
  (setq geiser-repl-skip-version-check-p t))

;; (setq debug-on-error t)                 ; workaround bug in haskell-mode inferior lol
(after! haskell
  (setq lsp-haskell-formatting-provider "ormolu")
  ;; (setq-hook! 'haskell-mode-hook +format-with 'ormolu)
  (setq haskell-interactive-popup-errors nil)
  (defun haskell-hoogle-lookup ()
    (interactive)
    (haskell-hoogle-start-server)
    (haskell-hoogle-lookup-from-local))
  (map! :localleader
        :map haskell-mode-map
        "l" #'haskell-hoogle-lookup))

(after! raku-mode
  (setq! raku-indent-offset tab-width)
  (add-hook 'raku-mode-hook (lambda () (set-input-method "TeX")))
  (add-hook 'raku-mode-hook (lambda () (add-to-list 'electric-indent-chars ?})))
  (add-hook 'raku-repl-mode-hook (lambda () (set-input-method "TeX")))
  (advice-add #'run-raku :filter-return (lambda (win) (window-buffer win))))

(after! rust-mode
  (defvar g/rustic-cargo-3ds nil
    "Set as t if we are in a cargo-3ds project.")
  (defun g/rustic-compilation-start-around (fn command &optional args)
    (funcall fn
             (if (and g/rustic-cargo-3ds (consp command))
                 (cons (car command) (cons "3ds" (cdr command)))
               command)
             args))
  (defun g/rustic-cargo-doc ()
    "Open the documentation for the current project in a browser.
The documentation is built if necessary."
    (interactive)
    (if (y-or-n-p "Open docs for dependencies as well?")
        ;; open docs only works with synchronous process
        (if g/rustic-cargo-3ds
            (shell-command (format "%s 3ds doc --open" (rustic-cargo-bin)))
          (shell-command (format "%s doc --open" (rustic-cargo-bin))))
      (if g/rustic-cargo-3ds
          (shell-command (format "%s 3ds doc --open --no-deps" (rustic-cargo-bin)))
        (shell-command (format "%s doc --open --no-deps" (rustic-cargo-bin))))))
  (advice-add #'rustic-cargo-doc :override #'g/rustic-cargo-doc)
  (advice-add #'rustic-compilation-start :around #'g/rustic-compilation-start-around)
  (setq rustic-analyzer-command '("rustup" "run" "stable" "rust-analyzer")))

(after! lua-mode
  (let ((lua-language-server-path
         (f-dirname (f-dirname (s-trim (shell-command-to-string "readlink -f `which lua-language-server`"))))))
    (setq lsp-clients-lua-language-server-bin (f-join lua-language-server-path "bin" "lua-language-server")
          lsp-clients-lua-language-server-main-location (f-join lua-language-server-path "share" "lua-language-server" "main.lua"))))

(after! lisp
  (setq! inferior-lisp-program "common-lisp.sh"))

(add-to-list 'auto-mode-alist '("\\.csx\\'" . csharp-mode))

(after! sly
  ;; This should be upstreamed
  ;; maybe sly-edit-uses for :references?
  ;; actually, maybe not. most packages don't add a definition handler for repls,
  ;; and anyways, 'v' shows source in a button, which these have
  ;; well, who cares about conventions, this seems useful
  (set-lookup-handlers! '(lisp-mode sly-apropos-mode sly-db-mode sly-trace-dialog-mode sly-mrepl-mode)
    :definition #'sly-edit-definition
    :documentation #'sly-describe-symbol)

  (map! :map sly-inspector-mode-map :n "<C-i>" #'sly-inspector-next) ; why evil-collection? why?
  (map! :map sly-inspector-mode-map :n "C-j" nil) ; C-i is the button for back, not C-j

  (defun g/lisp-add-to-link-farm (directory)
    (interactive "DDirectory: ")
    (let ((common-lisp-sys-dir (f-join (xdg-data-home) "common-lisp" "systems")))
      (f-mkdir-full-path common-lisp-sys-dir)
      (f-symlink directory (f-join common-lisp-sys-dir (f-filename directory)))))

  (setq sly-complete-symbol-function 'sly-flex-completions))

(after! lispy
  ;; lispy-mode-map-base uses copy-keymap instead of inheritance,
  ;; so we need to copy to each keymap individually
  (map! :map (lispy-mode-map-paredit lispy-mode-map-parinfer lispy-mode-map-evilcp lispy-mode-map-lispy)
        "<C-backspace>" 'lispy-backward-kill-word)
  (setq lispy-colon-p nil)
  (lispyville-set-key-theme '((operators normal)
                              c-w
                              c-u
                              commentary
                              (additional-wrap normal insert)
                              additional-movement ; could put under visual only
                              (prettify insert)
                              (atom-movement t)
                              slurp/barf-lispy additional additional-insert))
  ;; (add-to-list 'lispy-elisp-modes 'minibuffer-mode)
  ;; (add-to-list 'lispy-no-indent-modes 'minibuffer-mode)
  (add-to-list 'lispy-colon-no-space-regex '(fennel-mode . "")))

(after! cc-mode
  ;; the default of (setq c-basic-offset tab-width) that doom uses
  ;; doesn't play well with csharp
  (setq c-basic-offset 'set-from-style))

(setq-default tab-width 2)
(add-hook 'c-mode-hook 'google-set-c-style)
(add-hook 'c++-mode-hook 'google-set-c-style)

(after! evil
  (evil-escape-mode -1))

(defun insert-kbd-macro-in-register (register)
  "insert macro from register. prompt for register key
if no argument passed. you may need to revise inserted s-expression."
  (interactive "cthe register key:")
  (let* ((macro (cdr (assoc register register-alist)))
         (macro-string (with-temp-buffer
                         (setf last-kbd-macro macro)
                         (insert-kbd-macro '##)
                         (buffer-string))))
    (insert macro-string)))

(after! flycheck
  (setq-default flycheck-disabled-checkers '(emacs-lisp-checkdoc haskell-stack-ghc))
  (setq flycheck-global-modes '(not nix-mode))
  (keymap-set flycheck-mode-map "C-k" #'flycheck-explain-error-at-point))

(setq kill-buffer-query-functions
      (remq 'process-kill-buffer-query-function
            kill-buffer-query-functions))

(defun minibuffer-set-register (register)
  (interactive (list (register-read-with-preview "Set register: ")))
  (set-register register (read-string "Set: ")))

(map! :leader :n "r s" #'minibuffer-set-register)
(map! :leader :n "r i" #'insert-register)

;; `use-package!' declarations
;; see `packages.el' for info on packages

(setq elfeed-feeds
      '("https://hnrss.org/frontpage?comments=25"
        "https://hnrss.org/bestcomments"
        "https://www.youtube.com/feeds/videos.xml?channel_id=UC3ts8coMP645hZw9JSD3pqQ" ; andreas kling
        "https://www.youtube.com/feeds/videos.xml?channel_id=UCvVnz4iBRxBtVI2oe80S3kg" ; mhayashi
        "https://factorio.com/blog/rss"
        "https://xkcd.com/rss.xml"))
(after! elfeed
  (add-hook 'elfeed-search-mode-hook #'elfeed-update))

(defun g/skip-large-pdf-warning (orig-fn size op-type filename &optional offer-raw)
  (unless (and (equal op-type "open")
               (string-suffix-p ".pdf" filename t))
    (funcall orig-fn size op-type filename offer-raw)))

(advice-add #'abort-if-file-too-large :around #'g/skip-large-pdf-warning)

(after! pdf-tools
  (defun pdf-grep (search)
    (interactive "sSearch pdf: ")
    (let ((buf (generate-new-buffer "*pdfgrep*")))
      (start-process "pdfgrep" buf "pdfgrep" "-in" search (buffer-file-name))
      (display-buffer buf)))
  (keymap-set pdf-view-mode-map "M-/" #'pdf-grep))

(after! gptel
  (setq! gptel-model 'gpt-5.1)
  (setq! gptel-default-mode 'org-mode)
  (gptel-make-anthropic "Claude" :stream t :key gptel-api-key)
  ;; (setq! gptel-backend (gptel-make-openai "ChatGPT-new"
  ;;                        :key 'gptel-api-key
  ;;                        :stream t
  ;;                        :models '((gpt-5.1
  ;;                                   :description "The best model for coding and agentic tasks with configurable reasoning effort"
  ;;                                   :capabilities (media tool-use json url)
  ;;                                   :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp")
  ;;                                   :context-window 400
  ;;                                   :input-cost 1.25
  ;;                                   :output-cost 10
  ;;                                   :cuttoff-date "2024-09"))))
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "* ")
  (map! "C-:" #'gptel-abort)
  (defun gptel-send-shortened ()
    (interactive)
    (let ((gptel--system-message (concat gptel--system-message "\nDo only what is told, without any additional description or explanation. Generate ONLY what is told.")))
      (gptel-send)))
  (map! :leader :desc "Send to gptel (shortened)" "o l S" #'gptel-send-shortened)
  ;; (map! :map gptel-mode-map :n "" #'gptel-send-shortened)
  (advice-add #'gptel-request :around
              (lambda (func &optional prompt &rest args)
                (if (and (null (plist-get args :position))
                         (evil-visual-state-p)
                         (eq evil-visual-selection 'line))
                    (apply func prompt :position (max (point-min) (1- (region-end))) args)
                  (apply func prompt args))))
  (gptel-make-tool
   :name "execute-elisp"
   :function (lambda (code) (message (concat "llm code ran: " code)) (eval (read code)))
   :description "Run elisp in the current emacs session"
   :args (list '(:name "code"
                 :type string
                 :descripton "the elisp code to execute, remember to use parenthesis"))
   :category "emacs"))

;;; Defuns

;; use `keymap-local-set' instead of my old custom function, `my-buffer-local-set-key'

(unless (display-graphic-p)
  (use-package! corfu-terminal
    :config
    (corfu-terminal-mode +1)))

(use-package mcp
  :after gptel
  :custom (mcp-hub-servers
           `(("spotify" . (:command "uvx"
                           :args ("--python" "3.12" "--from" "git+https://github.com/varunneal/spotify-mcp" "spotify-mcp")
                           :env (:SPOTIFY_CLIENT_ID "4fd41a196eea4d209e77b7f30dc5de94"
                                 :SPOTIFY_CLIENT_SECRET "e38dd12ac38c4248b8d393193ca4602f"
                                 :SPOTIFY_REDIRECT_URI "http://127.0.0.1:8080/callback")))))
  :config
  (require 'mcp-hub)
  (require 'gptel-integrations))

(load-file "~/.config/doom/project-specific/blog.el")

;;; non-upstreamed workarounds (TODO?)

(after! gptel
  (add-hook 'gptel-context-buffer-mode-hook (lambda () (hl-line-mode -1))))

(defun doom-create-missing-directories-h ()
  "Automatically create missing directories when creating new files.
Modified to not show a blank buffer on usage."
  (unless (file-remote-p buffer-file-name)
    (let ((parent-directory (file-name-directory buffer-file-name)))
      (and (not (file-directory-p parent-directory))
           (y-or-n-p (format "Directory `%s' does not exist! Create it?"
                             parent-directory))
           (progn (make-directory parent-directory 'parents)
                  (find-file buffer-file-name)
                  t)))))

(map! "M-SPC" doom-leader-map) ; why is this bound to cycle-spacing?

(setq load-prefer-newer t)

(setq mcp-hub-servers
      `(("spotify" . (:command "uvx"
                      :args ("--python" "3.12" "--from" "git+https://github.com/varunneal/spotify-mcp" "spotify-mcp")
                      :env (:SPOTIFY_CLIENT_ID "4fd41a196eea4d209e77b7f30dc5de94"
                            :SPOTIFY_CLIENT_SECRET "e38dd12ac38c4248b8d393193ca4602f"
                            :SPOTIFY_REDIRECT_URI "http://127.0.0.1:8080/callback")))))
