;;; post-init.el --- DESCRIPTION -*- no-byte-compile: t; lexical-binding: t; -*-
(use-package exec-path-from-shell
  :init
  (defconst my/agent-cli-env-vars
    '("ANTHROPIC_API_KEY" "OPENAI_FIM_API_KEY" "GEMINI_API_KEY"
      "NODE_EXTRA_CA_CERTS" "LLM_GATEWAY_ADDR" "LLM_GATEWAY_API_KEY"
      "AI_PLATFORM_API_KEY" "AI_PLATFORM_API_KEY_PILOT"
      "AI_PLATFORM_API_KEY_USER" "PI_CONFIG_FILES")
    "Shell variables agent CLIs (omp/pi, LSP) need from the login shell.")
  (dolist (var my/agent-cli-env-vars)
    (exec-path-from-shell-copy-env var))
  (exec-path-from-shell-initialize))

;; Add Go bin and pnpm's global bin to exec-path
(add-to-list 'exec-path (expand-file-name "~/go/bin"))
(add-to-list 'exec-path (expand-file-name "~/Library/pnpm/bin"))

(setq auto-revert-remote-files t)

;; Emacs 30+ shows live errors (Eglot/Flymake) only in trusted folders, because
;; checking code can run code from the file. List only folders with your own code.
(setq trusted-content (list "~/Projects/" "~/dotfiles/"))

;; Project management with built-in project.el
(use-package project
  :ensure nil  ; builtin
  :bind (("C-c p f" . project-find-file)
         ("C-c p p" . project-switch-project)
         ("C-c p b" . consult-project-buffer)
         ("C-c p g" . consult-ripgrep)
         ("C-c p d" . project-dired))
  :custom
  ;; Where to search for projects
  (project-switch-commands
   '((project-find-file "Find file")
     (consult-project-buffer "Buffer")
     (consult-ripgrep "Ripgrep")
     (project-dired "Dired")
     (magit "Magit"))))
(use-package which-key
  :ensure nil ; builtin
  :defer t
  :commands which-key-mode
  :hook (after-init . which-key-mode)
  :custom
  (which-key-idle-delay 1.5)
  (which-key-idle-secondary-delay 0.25)
  (which-key-add-column-padding 1)
  (which-key-max-description-length 40))

(use-package compile-angel
  :ensure t
  :demand t
  :config
  ;; Set `compile-angel-verbose` to nil to suppress output from compile-angel.
  ;; Drawback: The minibuffer will not display compile-angel's actions.
  (setq compile-angel-verbose t)

  (compile-angel-on-load-mode)
  (add-hook 'emacs-lisp-mode-hook #'compile-angel-on-save-local-mode))

(defun my/eglot-format-buffer ()
  "Format the current buffer with Eglot when the buffer is managed."
  (when (and (fboundp 'eglot-managed-p) (eglot-managed-p))
    (eglot-format-buffer)))

;; Format on save. Runs in the background after the save and keeps point in place.
(use-package apheleia
  :ensure t
  :defer t
  :commands (apheleia-mode)
  :hook ((go-mode . apheleia-mode)
         (typescript-mode . my/typescript-format-on-save)))

(defun my/typescript-format-on-save ()
  "Format with oxfmt in projects configured for it, otherwise with Prettier."
  (when (locate-dominating-file default-directory ".oxfmtrc.json")
    (setq-local apheleia-formatter 'oxfmt))
  (apheleia-mode))



(use-package magit
  :ensure t
  :defer t
  :bind (("C-x g" . magit))
  :config
  (message "Magit loaded successfully"))

(use-package vertico
  ;; (Note: It is recommended to also enable the savehist package.)
  :ensure t
  :defer t
  :commands vertico-mode
  :hook (after-init . vertico-mode))

(use-package savehist
  :init
  (savehist-mode)
  :config
  (setq history-length 10000
	    history-delete-duplicates nil
	    savehist-save-minibuffer-history t)
  )


(use-package orderless
  ;; Vertico leverages Orderless' flexible matching capabilities, allowing users
  ;; to input multiple patterns separated by spaces, which Orderless then
  ;; matches in any order against the candidates.
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  ;; Marginalia allows Embark to offer you preconfigured actions in more contexts.
  ;; In addition to that, Marginalia also enhances Vertico by adding rich
  ;; annotations to the completion candidates displayed in Vertico's interface.
  :ensure t
  :defer t
  :commands (marginalia-mode marginalia-cycle)
  :hook (after-init . marginalia-mode))

(use-package embark
  ;; Embark is an Emacs package that acts like a context menu, allowing
  ;; users to perform context-sensitive actions on selected items
  ;; directly from the completion interface.
  :ensure t
  :defer t
  :commands (embark-act
             embark-dwim
             embark-export
             embark-collect
             embark-bindings
             embark-prefix-help-command)
  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)  ;; alternative for `describe-bindings'
   :map minibuffer-local-map
   ("C-c C-e" . embark-export)  ;; export to editable buffer
   ("C-c C-l" . embark-collect))

  :init
  (setq prefix-help-command #'embark-prefix-help-command)

  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  :ensure t
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package consult
  :ensure t
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)
         ("C-x b" . consult-buffer)
         ("C-x 4 b" . consult-buffer-other-window)
         ("C-x 5 b" . consult-buffer-other-frame)
         ("C-x t b" . consult-buffer-other-tab)
         ("C-x r b" . consult-bookmark)
         ("C-x p b" . consult-project-buffer)
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)
         ("M-g g" . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("M-g o" . consult-outline)
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find)
         ("M-s c" . consult-locate)
         ;;;; ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)
         ("M-s e" . consult-isearch-history)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)
         ("M-r" . consult-history))

  ;; Enable automatic preview at point in the *Completions* buffer.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  :init
  ;; Optionally configure the register formatting. This improves the register
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  :config
  ;; Include hidden files and config files in ripgrep searches
  (setq consult-ripgrep-args
        (concat consult-ripgrep-args " --hidden --glob=!.git/"))

  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   :preview-key '(:debounce 0.4 any))
  (setq consult-narrow-key "<"))





(use-package eglot
  :ensure nil
  :defer t
  :commands (eglot
             eglot-ensure
             eglot-rename
             eglot-format-buffer)
  :custom
  ;; Enable event logging for debugging (set to 0 to disable)
  (eglot-events-buffer-size 2000000)
  ;; Improve completion performance
  (eglot-sync-connect nil)
  (eglot-autoshutdown t)
  :config
  ;; Use only eglot completions (no buffer words, etc.)
  (setq completion-category-defaults nil)

  ;; Configure JSON language server to enable schema validation
  ;; The server should auto-detect $schema properties in JSON files
  (setq-default eglot-workspace-configuration
                '(:json (:validate (:enable t)
                        :format (:enable t))))

  ;; Note: Eglot has built-in support for vscode-json-languageserver
  ;; It will try these in order: vscode-json-language-server, vscode-json-languageserver, json-languageserver
  ;; No custom configuration needed
  )


(use-package easysession
  :ensure t
  :defer t
  :commands (easysession-switch-to
             easysession-save-as
             easysession-save-mode
             easysession-load-including-geometry)

  :custom
  (easysession-mode-line-misc-info t)  ; Display the session in the modeline
  (easysession-save-interval (* 10 60))  ; Save every 10 minutes

  :init
  ;; Key mappings:
  ;; C-c l for switching sessions
  ;; and C-c s for saving the current session
  (global-set-key (kbd "C-c l") 'easysession-switch-to)
  (global-set-key (kbd "C-c s") 'easysession-save-as)

  ;; The depth 102 and 103 have been added to to `add-hook' to ensure that the
  ;; session is loaded after all other packages. (Using 103/102 is particularly
  ;; useful for those using minimal-emacs.d, where some optimizations restore
  ;; `file-name-handler-alist` at depth 101 during `emacs-startup-hook`.)
  (add-hook 'emacs-startup-hook #'easysession-load-including-geometry 102)
  (add-hook 'emacs-startup-hook #'easysession-save-mode 103)

  :config
  (setq confirm-kill-emacs 'y-or-n-p)

  ;; Disabled: Auto-switching sessions on project switch interferes with multiple frames
  ;; Use C-c l to manually switch sessions if needed
  ;; (defun my/easysession-auto-save-on-project-switch ()
  ;;   "Automatically save/load session when switching projects."
  ;;   (when (project-current)
  ;;     (let* ((project-root (project-root (project-current)))
  ;;            (session-name (file-name-nondirectory (directory-file-name project-root))))
  ;;       (easysession-switch-to session-name))))

  ;; (advice-add 'project-switch-project :after
  ;;             (lambda (&rest _) (my/easysession-auto-save-on-project-switch)))
  )



(use-package corfu
  :ensure t
  :defer t
  :commands (corfu-mode global-corfu-mode)

  :hook ((prog-mode . corfu-mode)
         (shell-mode . corfu-mode)
         (eshell-mode . corfu-mode))

  :custom
  ;; Corfu behavior
  (corfu-auto t)                        ; Enable auto completion
  (corfu-auto-delay 0.2)                ; Delay before showing completions (seconds)
  (corfu-auto-prefix 2)                 ; Minimum characters to trigger completion
  (corfu-preview-current nil)           ; Don't preview current candidate
  (corfu-quit-no-match 'separator)      ; Don't quit if no match, allow typing
  (corfu-quit-at-boundary 'separator)   ; Don't quit at completion boundary
  (corfu-cycle t)                       ; Enable cycling through candidates

  ;; Hide commands in M-x which do not apply to the current mode.
  (read-extended-command-predicate #'command-completion-default-include-p)
  ;; Disable Ispell completion function. As an alternative try `cape-dict'.
  (text-mode-ispell-word-completion nil)
  (tab-always-indent 'complete)

  :bind (:map corfu-map
              ("TAB" . corfu-next)          ; Next completion
              ([tab] . corfu-next)
              ("S-TAB" . corfu-previous)    ; Previous completion
              ([backtab] . corfu-previous)
              ("RET" . corfu-insert)        ; Insert completion
              ([return] . corfu-insert)
              ([escape] . corfu-quit)       ; Close the popup, keep typed text
              ;; Leave the arrows (and C-n/C-p) for moving the cursor
              ("<up>" . nil)
              ("<down>" . nil)
              ([remap next-line] . nil)
              ([remap previous-line] . nil)
              ("M-d" . corfu-show-documentation)  ; Show documentation
              ("M-l" . corfu-show-location))      ; Show location

  ;; Enable Corfu
  :config
  (global-corfu-mode))





;; Pulsar: Flash/pulse lines to draw attention (especially useful for minibuffer)
(use-package pulsar
  :ensure t
  :config
  (setq pulsar-pulse t)
  (setq pulsar-delay 0.055)
  (setq pulsar-iterations 10)
  (pulsar-global-mode 1)

  ;; Pulse when minibuffer opens to make prompts more noticeable
  (add-hook 'minibuffer-setup-hook #'pulsar-pulse-line)

  ;; Recommended hooks for common navigation scenarios
  (add-hook 'next-error-hook #'pulsar-pulse-line)  ; M-g n/p (flymake, grep, etc.)
  (add-hook 'imenu-after-jump-hook #'pulsar-pulse-line)  ; M-g i (imenu)
  (add-hook 'consult-after-jump-hook #'pulsar-pulse-line)  ; consult navigation
  (add-hook 'xref-after-jump-hook #'pulsar-pulse-line)  ; M-. (go to definition)
  (add-hook 'xref-after-return-hook #'pulsar-pulse-line)  ; M-, (go back)
  (add-hook 'isearch-update-post-hook #'pulsar-pulse-line)  ; C-s (search)

  ;; Pulse after window/buffer changes
  (add-hook 'window-selection-change-functions
            (lambda (_)
              (pulsar-pulse-line))))

;; Show project directory in window title
(setq frame-title-format
      '(:eval
        (let ((project (project-current)))
          (if project
              ;; Show: filename [project-name]
              (format "%s [%s]"
                      (if buffer-file-name
                          (file-name-nondirectory buffer-file-name)
                        "%b")
                      (file-name-nondirectory
                       (directory-file-name (project-root project))))
            ;; No project: just show buffer name or file path
            (if buffer-file-name
                (abbreviate-file-name buffer-file-name)
              "%b")))))

;; Hide warnings and display only errors
(setq warning-minimum-level :error)

;; Display of line numbers in the buffer:
(display-line-numbers-mode 1)

(unless (and (eq window-system 'mac)
             (bound-and-true-p mac-carbon-version-string))
  ;; Enables `pixel-scroll-precision-mode' on all operating systems and Emacs
  ;; versions, except for emacs-mac.
  ;;
  ;; Enabling `pixel-scroll-precision-mode' is unnecessary with emacs-mac, as
  ;; this version of Emacs natively supports smooth scrolling.
  ;; https://bitbucket.org/mituharu/emacs-mac/commits/65c6c96f27afa446df6f9d8eff63f9cc012cc738
  (setq pixel-scroll-precision-use-momentum nil) ; Precise/smoother scrolling
  (pixel-scroll-precision-mode 1))

;; Display the time in the modeline
(display-time-mode 1)

;; Increase all UI font size by 1 point
(set-face-attribute 'default nil :height 150)  ; Default text (was ~120)

;; Make active window more obvious with distinct colors
(set-face-attribute 'mode-line nil
                    :background "#3a3a3a"
                    :foreground "#ffffff"
                    :box '(:line-width 2 :color "#5f87af"))
(set-face-attribute 'mode-line-inactive nil
                    :background "#1c1c1c"
                    :foreground "#808080"
                    :box '(:line-width 1 :color "#2a2a2a"))

;; Thicker window dividers for easier mouse grabbing
(window-divider-mode 1)
(setq window-divider-default-right-width 4)   ; Thicker right divider
(setq window-divider-default-bottom-width 4)  ; Thicker bottom divider
(setq window-divider-default-places 'right-only) ; Show dividers on right side
;; Darker divider color
(set-face-attribute 'window-divider nil :foreground "#444444")
(set-face-attribute 'window-divider-first-pixel nil :foreground "#444444")
(set-face-attribute 'window-divider-last-pixel nil :foreground "#444444")

;; Highlight current line globally (no underline, just background)
(global-hl-line-mode 1)
(set-face-attribute 'hl-line nil :underline nil :background "#2a2a2a")

;; Paren match highlighting
(show-paren-mode 1)

;; Track changes in the window configuration, allowing undoing actions such as
;; closing windows.
(winner-mode 1)

;; Easy window navigation with Cmd+Arrow keys (macOS) or Ctrl+Alt+Arrow keys (Linux)
;; On Linux the window manager owns Super+arrows, and Shift+arrows selects text.
(windmove-default-keybindings (if (eq system-type 'darwin) 'super '(control meta)))

;; C-x <left>/<right> skip Dired buffers (killing a buffer can still return to one)
(setq switch-to-prev-buffer-skip
      (lambda (_window buffer bury-or-kill)
        (and (not bury-or-kill)
             (with-current-buffer buffer (derived-mode-p 'dired-mode)))))

;; Move the current line, or the selected lines, up and down with Alt+Up/Down
(use-package move-text
  :ensure t
  :bind (("M-<up>" . move-text-up)
         ("M-<down>" . move-text-down)))

;; Replace selected text with typed text
(delete-selection-mode 1)

;; Delete word backward without adding to kill ring
(defun delete-word-backward ()
  "Delete word backward without adding to kill ring."
  (interactive)
  (delete-region (point) (progn (backward-word) (point))))

;; Keybindings
;; Rebind M-backspace and C-backspace to delete instead of kill
(global-set-key (kbd "M-<backspace>") 'delete-word-backward)
(global-set-key (kbd "M-DEL") 'delete-word-backward)
(global-set-key (kbd "C-<backspace>") 'delete-word-backward)

(global-set-key (kbd "C-c d") 'dired-jump)  ; Jump to dired (d for dired, left hand friendly)
(global-set-key (kbd "C-x C-d") 'ibuffer)

(global-set-key (kbd "C-a")
		(defun back-to-indentation-or-beginning () (interactive)
		       (if (= (point) (progn (back-to-indentation) (point)))
			       (beginning-of-line))))
;; / keybindings

(use-package uniquify
  :ensure nil
  :defer t
  :custom
  (uniquify-buffer-name-style 'reverse)
  (uniquify-separator "•")
  (uniquify-after-kill-buffer-p t)
  (uniquify-ignore-buffers-re "^\\*"))

;; Window dividers separate windows visually. Window dividers are bars that can
;; be dragged with the mouse, thus allowing you to easily resize adjacent
;; windows.
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Window-Dividers.html
(add-hook 'after-init-hook #'window-divider-mode)

;; Automatically hide file details (permissions, size, modification date, etc.)
;; in Dired buffers for a cleaner display.
(add-hook 'dired-mode-hook #'dired-hide-details-mode)


(use-package dockerfile-mode
  :ensure t
  :defer t)

;; YAML configuration
(use-package yaml-mode
  :ensure t
  :defer t
  :mode (("\\.yml\\'" . yaml-mode)
         ("\\.yaml\\'" . yaml-mode))
  :hook (yaml-mode . (lambda ()
                       (define-key yaml-mode-map "\C-m" 'newline-and-indent))))

;; Python configuration with LSP
(use-package python
  :ensure nil  ; built-in
  :defer t
  :hook ((python-mode . eglot-ensure)
         (python-ts-mode . eglot-ensure))
  :bind (:map python-mode-map
              ("M-?" . xref-find-references)     ; Find all references
              ("C-c C-d" . eldoc-doc-buffer)     ; Show documentation
              ("C-c ! n" . flymake-goto-next-error)      ; Next error
              ("C-c ! p" . flymake-goto-prev-error)      ; Previous error
              ("C-c ! l" . flymake-show-buffer-diagnostics) ; List all errors
              ("C-c ! e" . flymake-show-diagnostic))     ; Show error at point
  :config
  ;; Use Python 3 by default
  (setq python-shell-interpreter "python3")

  ;; Configure eglot to use pyright (full LSP) + ruff (linting/formatting)
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(python-mode . ("pyright-langserver" "--stdio"))))

  ;; Format buffer before saving when Eglot is active.
  (add-hook 'before-save-hook #'my/eglot-format-buffer nil t)

  ;; Add Python navigation to cheat-sheet
  (with-eval-after-load 'help
    (add-to-list 'help-quick-sections
                 '("Python Navigation"
                   (xref-find-definitions . "M-.: jump to def")
                   (xref-pop-marker-stack . "M-,: jump back")
                   (xref-find-references . "M-?: find refs")
                   (eldoc-doc-buffer . "C-c C-d: show docs")
                   (eglot-rename . "rename symbol")
                   (flymake-show-diagnostic . "C-c ! e: show error")
                   (flymake-goto-next-error . "C-c ! n: next error")
                   (flymake-goto-prev-error . "C-c ! p: prev error")))))

;; JSON: built-in js-json-mode by default; Eglot provides schema validation.
(use-package js-mode
  :ensure nil
  :defer t
  :hook ((js-json-mode . eglot-ensure))
  :config
  (add-hook 'json-ts-mode-hook #'eglot-ensure)
  (add-hook 'json-ts-mode-hook
            (lambda ()
              (add-hook 'before-save-hook #'json-pretty-print-buffer nil t))))

(use-package go-mode
  :ensure t
  :defer t
  :hook ((go-mode . eglot-ensure)
         (go-ts-mode . eglot-ensure))
  :bind (:map go-mode-map
              ("M-?" . xref-find-references)     ; Find all references
              ("C-c C-d" . eldoc-doc-buffer)     ; Show documentation
              ("C-c ! n" . flymake-goto-next-error)      ; Next error
              ("C-c ! p" . flymake-goto-prev-error)      ; Previous error
              ("C-c ! l" . flymake-show-buffer-diagnostics) ; List all errors
              ("C-c ! e" . flymake-show-diagnostic))     ; Show error at point
  :config
  ;; Set gofmt as the format command
  (setq gofmt-command "gofmt")

  ;; Add Go navigation to cheat-sheet
  (with-eval-after-load 'help
    (add-to-list 'help-quick-sections
                 '("Go Navigation"
                   (xref-find-definitions . "jump to def")
                   (xref-pop-marker-stack . "jump back")
                   (xref-find-references . "find refs")
                   (eldoc-doc-buffer . "show docs")
                   (eglot-rename . "rename")
                   (flymake-show-diagnostic . "show error")
                   (flymake-goto-next-error . "next error")
                   (flymake-goto-prev-error . "prev error")))

    ;; Add Search to cheat-sheet
    (add-to-list 'help-quick-sections
                 '("Search & Navigation"
                   (consult-ripgrep . "M-s r: ripgrep in project")
                   (consult-line . "M-s l: search current buffer")
                   (consult-line-multi . "M-s L: search all buffers")
                   (consult-find . "M-s d: find files")
                   (dired-jump . "C-c d: jump to dired")
                   (consult-imenu . "M-g i: jump to symbol")
                   (consult-goto-line . "M-g g: goto line")
                   (consult-project-buffer . "C-c p b: project buffers")))

    ;; Add Autocomplete to cheat-sheet
    (add-to-list 'help-quick-sections
                 '("Autocomplete (Corfu)"
                   (completion-at-point . "C-M-i: manual complete")
                   (corfu-next . "TAB: next completion")
                   (corfu-previous . "S-TAB: previous completion")
                   (corfu-insert . "RET: accept completion")
                   (corfu-show-documentation . "M-d: show docs")
                   (corfu-show-location . "M-l: show location")))))

;;   :ensure t
;;   :defer t
;;   :init
;;   (dirvish-override-dired-mode)
;; 
;; )

;; (use-package dirvish
;;   :ensure t
;;   :init
;;   (dirvish-override-dired-mode)
;;   :config
;;   ;;(dirvish-peek-mode)
;;   ;;(dirvish-side-follow-mode)
;;   :custom
;;   (delete-by-moving-to-trash t)
;;   (dired-listing-switches
;;    "-l --almost-all --human-readable --group-directories-first --no-group")
;;   (dirvish-attributes
;;    '(vc-state subtree-state all-the-icons collapse file-time file-size))
;;   (dirvish-quick-access-entries
;;    '(("j" "~/"              "Home")
;;      ("d" "~/Downloads/"    "Downloads")
;;      ("D" "~/Documents/"    "Documents")
;;      ("p" "~/proj/"         "Projects")
;;      ("c" "~/cloud/"         "Projects")
;;      ("/" "/"               "Root")))
;;   :bind
;;   (("C-c d" . 'dirvish)
;;    ("C-=" . 'dirvish-side)
;;    :map dirvish-mode-map
;;    ("a"   . dirvish-quick-access)
;;    ("f"   . dirvish-file-info-menu)
;;    ("z"   . dirvish-history-last)
;;    ("J"   . dirvish-history-jump)
;;    ("y"   . dirvish-yank-menu)
;;    ("TAB" . dirvish-subtree-toggle)
;;    ("M-f" . dirvish-history-go-forward)
;;    ("M-b" . dirvish-history-go-backward)
;;    ("M-l" . dirvish-ls-switches-menu)
;;    ("M-m" . dirvish-mark-menu)
;;    ("M-t" . dirvish-layout-toggle)
;;    ("M-s" . dirvish-setup-menu)
;;    ("M-e" . dirvish-emerge-menu)
;;    ("M-j" . dirvish-fd-jump)))


;; Dired arrow navigation - uses built-ins with position memory
(defvar dired--nav-history (make-hash-table :test 'equal)
  "Tracks cursor position per directory for arrow navigation.")

(defun dired-arrow-up ()
  "Go up to parent. Remembers position for `dired-arrow-down'."
  (interactive)
  (let ((file (dired-get-filename nil t)))
    (when file
      (puthash (dired-current-directory) file dired--nav-history))
    (dired-up-directory)))

(defun dired-arrow-down ()
  "Enter directory, restore previous position if available."
  (interactive)
  (let* ((target (ignore-errors (dired-get-file-for-visit)))
         (target-dir (and target
                          (file-directory-p target)
                          (file-name-as-directory target)))
         (saved (and target-dir (gethash target-dir dired--nav-history))))
    (ignore-errors (dired-find-file))
    (when (and saved (eq major-mode 'dired-mode))
      (dired-goto-file saved))))

(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "<left>") 'dired-arrow-up)
  (define-key dired-mode-map (kbd "<right>") 'dired-arrow-down)
  (with-eval-after-load 'evil
    (evil-define-key 'normal dired-mode-map
      (kbd "h") 'dired-arrow-up
      (kbd "l") 'dired-arrow-down)))

;;(setq ls-lisp-dirs-first t)

;;(setq dired-listing-switches "-al --group-directories-first")

;; Load TRAMP and Docker/Podman support
(require 'tramp)
(require 'tramp-container)
(tramp-register-file-name-handlers)

;; TRAMP configuration
(with-eval-after-load 'tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  (add-to-list 'tramp-remote-path "/opt/homebrew/bin")
  ;; Plain "bash" is looked up on PATH, locally and on remote hosts (NixOS has no /bin/bash).
  (setq explicit-shell-file-name "bash"
        enable-connection-local-variables t)
  ;; Run async remote processes (consult-ripgrep, compile, eglot) on the
  ;; Mac mini instead of silently falling back to the local machine.
  ;; The connection-local `tramp-remote-path' keeps the ssh command line
  ;; under macOS PIPE_BUF (512); the login PATH is too long.
  (connection-local-set-profile-variables
   'macmini-remote
   '((tramp-direct-async-process . t)
     (tramp-remote-path
      "/opt/homebrew/bin" "/opt/homebrew/sbin" "/Users/upwork/.local/bin"
      "/usr/local/bin" "/usr/bin" "/bin" "/usr/sbin" "/sbin")))
  (connection-local-set-profiles
   '(:application tramp :machine "upwork-macmini")
   'macmini-remote))

(defconst my/macmini-projects-root "/ssh:upwork-macmini:~/projects/"
  "Root directory holding the Mac mini's checkouts.")

(defun my/macmini-projects-refresh ()
  "Add every git repo under `my/macmini-projects-root' to the known projects."
  (interactive)
  (require 'project)
  (let ((n 0))
    (dolist (dir (directory-files my/macmini-projects-root t "\\`[^.]"))
      (when (and (file-directory-p dir)
                 (file-exists-p (expand-file-name ".git" dir)))
        (project-remember-project (list 'vc 'Git (file-name-as-directory dir)) 'no-write)
        (setq n (1+ n))))
    (project--write-project-list)
    (message "Registered %d Mac mini projects" n)))


;; JavaScript/TypeScript configuration with typescript-language-server
(use-package typescript-mode
  :ensure t
  :defer t
  :mode (("\\.ts\\'" . typescript-mode)
         ("\\.tsx\\'" . typescript-mode))
  :hook ((typescript-mode . eglot-ensure))
  :bind (:map typescript-mode-map
             ("M-?" . xref-find-references)
             ("C-c C-d" . eldoc-doc-buffer)
             ("C-c ! n" . flymake-goto-next-error)
             ("C-c ! p" . flymake-goto-prev-error)
             ("C-c ! l" . flymake-show-buffer-diagnostics)
             ("C-c ! e" . flymake-show-diagnostic)))

(use-package js-mode
  :ensure nil  ; built-in
  :defer t
  :mode (("\\.js\\'" . js-mode)
         ("\\.jsx\\'" . js-mode)
         ("\\.mjs\\'" . js-mode))
  :hook ((js-mode . eglot-ensure))
  :bind (:map js-mode-map
             ("M-?" . xref-find-references)
             ("C-c C-d" . eldoc-doc-buffer)
             ("C-c ! n" . flymake-goto-next-error)
             ("C-c ! p" . flymake-goto-prev-error)
             ("C-c ! l" . flymake-show-buffer-diagnostics)
             ("C-c ! e" . flymake-show-diagnostic))
  :config
  (add-hook 'before-save-hook #'my/eglot-format-buffer nil t))

;; Configure eglot to use typescript-language-server for JS/TS
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((js-mode typescript-mode) . ("typescript-language-server" "--stdio"))))

;; Vue: web-mode edits Vue templates without tree-sitter grammars.
(use-package web-mode
  :ensure t
  :defer t
  :mode ("\\.vue\\'" . web-mode)
  :hook ((web-mode . eglot-ensure)))


;; Multiple cursors: select text, add cursors, edit everywhere at once.
;; Enter or C-g finishes. C-; r puts a cursor on every selected line.
(use-package multiple-cursors
  :ensure t
  :custom
  (mc/always-run-for-all t)  ; Never stop to ask about custom commands (C-a, M-DEL)
  :bind (("C->" . mc/mark-next-like-this-symbol)
         ("C-<" . mc/mark-previous-like-this-symbol)
         :prefix-map my/mc-map
         :prefix "C-;"
         ("C-;" . mc/mark-all-like-this-dwim)
         (";" . mc/mark-all-like-this-dwim)
         ("r" . mc/edit-lines)))


(setq  ls-lisp-use-insert-directory-program nil)
(setq ls-lisp-dirs-first t)

;; Remove exit confirmation
(setq confirm-kill-emacs nil)

;; Replace yes/no prompts with y/n
(defalias 'yes-or-no-p 'y-or-n-p)

;(use-package claudemacs
;  :vc (:url "https://github.com/cpoile/claudemacs"))

;; Denote - Simple, file-name based note-taking
(use-package denote
  :ensure t
  :defer t
  :bind (("C-c n n" . denote)
         ("C-c n o" . denote-open-or-create)
         ("C-c n l" . denote-link)
         ("C-c n b" . denote-backlinks)
         ("C-c n r" . denote-rename-file))
  :custom
  (denote-directory (expand-file-name "~/Sync/notes/"))
  (denote-known-keywords '("emacs" "project" "idea" "reference"))
  (denote-file-type 'org))

(use-package consult-denote
  :ensure t
  :after denote
  :config
  (consult-denote-mode 1))




(use-package textui
  :vc (:url "https://github.com/yibie/textui" :rev :newest))

(use-package md-mode
  :vc (:url "https://github.com/yibie/md-mode" :rev :newest)
  :mode ("\\.md\\'" . md-mode)
  :init
  ;; Only where Mermaid comes from the snap: that mmdc cannot read hidden
  ;; directories such as ~/.emacs.d, so cache and config live under its visible
  ;; common directory. Elsewhere md-mode uses its defaults.
  (when (file-directory-p "~/snap/mermaid-cli/common/")
    (setq md-render-cache-directory "~/snap/mermaid-cli/common/md-render/"))
  :config
  ;; Raise Mermaid's default size limits so large graphs render.
  (advice-add 'md-render--media-command :filter-return
              (lambda (result)
                (if (and (string-match-p "mmdc" (car (car result)))
                         (file-exists-p "~/snap/mermaid-cli/common/mermaid-config.json"))
                    (cons (append (car result)
                                  (list "--configFile"
                                        (expand-file-name "~/snap/mermaid-cli/common/mermaid-config.json")))
                          (cdr result))
                  result))))

;; agent-shell brings omp into Emacs over ACP. omp is the only ACP
;; agent installed, so use it directly instead of prompting.
(use-package agent-shell
  :ensure t
  :init
  (setq agent-shell-preferred-agent-config 'omp)
  :bind ("C-c a" . agent-shell))
