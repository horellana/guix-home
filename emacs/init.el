;;; -*- lexical-binding: t; -*-

(load (expand-file-name "guix-config.el" user-emacs-directory) t)

(setq gc-cons-threshold 100000000)
(setq read-process-output-max (* 10 1024 1024))
(setq native-comp-async-jobs-number 4)

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

(when (file-exists-p custom-file)
  (load custom-file))

(require 'use-package)

;; Tree-sitter grammars are installed via Guix into the home profile; tell
;; treesit where to find them so *-ts-mode can load them when the mode starts.
(add-to-list 'treesit-extra-load-path
	     (expand-file-name "~/.guix-home/profile/lib/tree-sitter/"))

;; rust-ts-mode only registers .rs in auto-mode-alist at load time, and that form
;; is not autoloaded, so register it explicitly here.
(add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-ts-mode))

;; kotlin-ts-mode is a third-party package (Emacs has no built-in Kotlin ts
;; mode) and autoloads only the mode itself, never auto-mode-alist.
(add-to-list 'auto-mode-alist '("\\.kts?\\'" . kotlin-ts-mode))

(use-package envrc
  :config
  (envrc-global-mode))

;; ... (Keep your existing use-package blocks) ...
;; Tema del sistema (ver CLAUDE.md): modus-vivendi ya tiene fondo #000000;
;; se ajustan a la paleta común el texto, superficies, bordes y el acento
;; azul #2777ff.  Los colores de sintaxis se dejan los de modus.
(use-package modus-themes
  :ensure nil
  :init
  (setq modus-vivendi-palette-overrides
        '((bg-main "#000000")
          (fg-main "#e0e0e0")
          (fg-dim "#7d7d7c")
          (bg-dim "#111111")
          (bg-inactive "#111111")
          (bg-active "#222222")
          (border "#222222")
          (fringe bg-main)
          (cursor "#2777ff")
          (bg-hl-line "#111111")
          (bg-region "#183f8c")
          (fg-region unspecified)
          (bg-completion "#183f8c")
          (bg-mode-line-active "#111111")
          (fg-mode-line-active "#e0e0e0")
          (border-mode-line-active "#222222")
          (bg-mode-line-inactive "#000000")
          (fg-mode-line-inactive "#7d7d7c")
          (border-mode-line-inactive "#222222")))
  :config (load-theme 'modus-vivendi t))
;; (use-package doom-themes :config (load-theme 'doom-laserwave t))
;; Modeline: los modos secundarios (yas, SP, envrc…) quedan ocultos; el estado
;; de evil va como icono.  Colores de la paleta del escritorio: la barra y lo
;; resaltado en el acento #2777ff, el fondo lo pone modus (bg-mode-line-active).
;; La fuente base es "Noto Sans Mono Medium" y "Symbols Nerd Font Mono" solo
;; trae variante Regular: si el icono hereda el peso medium, Emacs no encuentra
;; la fuente y pinta cuadros vacíos.  Registrarla en el fontset para los rangos
;; de nerd-icons hace que se use sin importar el peso.
;; En terminal (-nw) no hay fontset gráfico y la llamada falla.
(use-package nerd-icons :config (when (display-graphic-p) (nerd-icons-set-font)))
(use-package doom-modeline
  :init (doom-modeline-mode 1)
  :custom
  (doom-modeline-height 28)
  (doom-modeline-bar-width 4)
  (doom-modeline-buffer-file-name-style 'truncate-upto-project)
  (doom-modeline-minor-modes nil)
  (doom-modeline-modal-icon t)
  (doom-modeline-buffer-encoding nil)
  :custom-face
  (doom-modeline-bar ((t (:background "#2777ff"))))
  (doom-modeline-bar-inactive ((t (:background "#222222"))))
  (doom-modeline-buffer-file ((t (:foreground "#e0e0e0" :weight bold))))
  (doom-modeline-project-dir ((t (:foreground "#2777ff" :weight bold))))
  (doom-modeline-info ((t (:foreground "#2777ff"))))
  (doom-modeline-evil-emacs-state ((t (:foreground "#7d7d7c"))))
  (doom-modeline-evil-normal-state ((t (:foreground "#2777ff"))))
  (doom-modeline-evil-insert-state ((t (:foreground "#e0e0e0")))))
;; (use-package all-the-icons :after (doom-modeline) :if (display-graphic-p))

;; ... (Keep Vertico, Consult, etc.) ...
(use-package vertico :init (vertico-mode))
(use-package orderless
  :init
  (setq completion-styles '(orderless)
	completion-category-defaults nil
	completion-category-overrides '((file (styles partial-completion)))))
(use-package marginalia :init (marginalia-mode))
;; Example configuration for Consult
(use-package consult
  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g r" . consult-grep-match)
         ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find)                  ;; Alternative: consult-fd
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<")) ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)

(use-package embark
  :bind (("C-." . embark-act))
  :init (setq prefix-help-command #'embark-prefix-help-command))
(use-package embark-consult :after (embark consult))

(use-package corfu
  :init (progn
	  (global-corfu-mode)
	  (corfu-history-mode)
	  (corfu-popupinfo-mode)))

;; ... (Keep Org Roam) ...
(use-package org-roam
  :commands (org-agenda)
  :custom
  (org-roam-directory (file-truename "~/.emacs.d/org-roam"))
  (org-roam-dailies-directory "daily/")
  (org-roam-completion-everywhere t)

  :bind (("C-c n f" . org-roam-node-find)
	 ("C-c n i" . org-roam-node-insert)
	 ;; Dailies bindings
	 ("C-c n d n" . org-roam-dailies-capture-today)
	 ("C-c n d d" . org-roam-dailies-goto-today)
	 ("C-c n d y" . org-roam-dailies-goto-yesterday)
	 ("C-c n d t" . org-roam-dailies-goto-tomorrow))

  :config (progn
	    (with-eval-after-load "org-roam"
	      (progn 
		(setq org-agenda-files
		      (-map  (lambda (path)
			       (file-name-concat org-roam-directory path))
			     (-filter (lambda (path)
					(not (or (equal "." path)
						 (equal ".." path))))
				      (directory-files org-roam-directory))))))
	    (org-roam-db-autosync-enable)))

(use-package consult-org-roam
  :after (org-roam)
  :config (progn
	    (consult-org-roam-mode 1)))

(use-package flymake-flycheck :hook
  ((prog-mode . flymake-mode)
   (flymake-mode . flymake-flycheck-auto)))

;; Los entornos generados por la skill guix-dev-env viven en subcarpetas de un
;; repo mayor (p. ej. scripts/wallpaper-downloader dentro de guix-home).
;; project.el devolvería la raíz git, así que los LSP arrancan ahí y no ven el
;; pyproject.toml / Cargo.toml / go.mod del subproyecto. Como esa skill siempre
;; escribe un manifest.scm, lo usamos como marca de raíz de proyecto.
(with-eval-after-load 'project
  (defun horellana/project-find-guix-shell (dir)
    (when-let* ((root (locate-dominating-file dir "manifest.scm")))
      (setq root (expand-file-name root))
      ;; Si ese mismo directorio ya es una raiz VC (p. ej. este propio repo,
      ;; o gba-emulator-apk), cedemos a project-try-vc: usar 'transient ahi
      ;; hace que project-find-file recorra TODO el filesystem sin respetar
      ;; .gitignore (build/, .android/, .gradle/... miles de archivos).
      (unless (seq-some (lambda (marker) (file-exists-p (expand-file-name marker root)))
                         '(".git" ".hg" ".bzr" ".svn"))
        (cons 'transient root))))
  (add-to-list 'project-find-functions #'horellana/project-find-guix-shell))

(use-package eglot
  :commands (eglot eglot-ensure)
  :hook ((python-mode . eglot-ensure)
         (kotlin-ts-mode . eglot-ensure))
  :config
  ;; Crates de Rust anidados dentro de un repo más grande (p. ej. este mismo,
  ;; scripts/wallpapers-downloader): project.el usa la raíz git, así que
  ;; rust-analyzer recibe esa raíz, no encuentra el Cargo.toml y falla la
  ;; discovery del workspace. Se lo indicamos por initializationOptions
  ;; (linkedProjects), detectando el Cargo.toml más cercano al buffer.
  (defun horellana/rust-analyzer-init-options (&optional _server)
    (when-let* ((cargo (locate-dominating-file
                        (or (buffer-file-name) default-directory) "Cargo.toml"))
                (proj (project-current))
                (root (project-root proj)))
      `(:linkedProjects
        [,(file-relative-name (expand-file-name "Cargo.toml" cargo) root)])))
  (add-to-list 'eglot-server-programs
               '((rust-ts-mode rust-mode) . ("rust-analyzer"
                  :initializationOptions horellana/rust-analyzer-init-options)))
  ;; eglot ofrece pylsp y ruff para Python; ruff-server solo hace lint/formato.
  ;; Fijamos pylsp (jedi -> completado) y los diagnósticos de ruff llegan por su
  ;; plugin python-lsp-ruff.
  (add-to-list 'eglot-server-programs '((python-mode python-ts-mode) . ("pylsp")))
  ;; kotlin-lsp es el servidor de JetBrains sobre la plataforma IntelliJ.  Sin
  ;; --system-path guarda sus índices en /tmp/idea-system<aleatorio>, o sea que
  ;; reimporta el proyecto Gradle entero en cada arranque de Emacs.
  (add-to-list 'eglot-server-programs
               `((kotlin-ts-mode kotlin-mode)
                 . ("kotlin-lsp" "--stdio"
                    ,(concat "--system-path="
                             (expand-file-name
                              "kotlin-lsp"
                              (or (getenv "XDG_CACHE_HOME") "~/.cache")))))))

(use-package eldoc-box :after eldoc :bind (("C-c K" . eldoc-box-help-at-point)))
;; Cargar todos los snippets cuesta ~0,9 s: se difiere a 2 s de inactividad.
(use-package yasnippet :defer 2 :config (yas-global-mode 1))
(use-package yasnippet-snippets :after (yasnippet))

(use-package smartparens-config
  :ensure nil
  :init (progn
	  (setq sp-base-key-bindings 'paredit)
	  (smartparens-global-mode))
  
  :config (progn
	    (define-key smartparens-mode-map (kbd "M-s") nil)
	    (define-key smartparens-mode-map (kbd "M-S") #'sp-splice-sexp)
	    (add-hook 'smartparens-mode-hook #'smartparens-strict-mode)))

(use-package which-key
  :defer t
  :config (progn
	    (which-key-mode)))

(use-package evil :init (evil-mode 1)
  ;; Terminales eat (también las sesiones de claude-manager) y el panel de
  ;; claude-manager: tienen sus propias teclas, así que arrancan en estado
  ;; emacs, no en normal.
  :config
  (evil-set-initial-state 'eat-mode 'emacs)
  (evil-set-initial-state 'claude-manager-panel-mode 'emacs))
(use-package evil-leader
  :after evil
  :config
  (evil-leader/set-key "w" 'save-buffer)
  (global-evil-leader-mode))
(use-package evil-commentary :after evil :hook (prog-mode . evil-commentary-mode))
(use-package evil-org :hook ((org-mode . evil-org-mode))
  :config (require 'evil-org-agenda) (evil-org-agenda-set-keys))

(use-package project :defer t)
(use-package magit :commands (magit-status))
(use-package plantuml-mode)
(use-package jsdoc :commands (jsdoc))

(use-package scheme
  :ensure nil ;; Built-in
  :hook
  (scheme-mode . smartparens-mode)
  (scheme-mode . font-lock-mode))

(use-package emacs-guix
  :hook 
  (scheme-mode . guix-prettify-mode)
  :config
  (setq guix-directory "~/.config/guix/current"))

(use-package arei
  :disabled t)

(use-package dumb-jump
  :defer t
  ;; dumb-jump-xref-activate tiene autoload: basta con registrar el hook.
  :init (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(use-package geiser
  :hook (scheme-mode . geiser-mode)
  :config
  (setq geiser-default-implementation 'guile)
  (setq geiser-active-implementations '(guile))
  (setq geiser-connection-timeout 30))

(use-package geiser-guile
  :after geiser
  :config
  (add-to-list 'geiser-guile-load-path 
	       "~/.config/guix/current/share/guile/site/3.0")
  
  (add-to-list 'geiser-guile-load-path 
	       "~/.config/guix/current/lib/guile/3.0/site-ccache"))

(use-package flycheck-guile
  :after flycheck
  :config
  (setq flycheck-guile-library-path 
        '("~/.config/guix/current/share/guile/site/3.0"
          "~/.config/guix/current/lib/guile/3.0/site-ccache")))

;; Panel de sesiones de Claude Code (paquete emacs-claude-manager de Guix).
(use-package claude-manager
  :commands (claude-manager)
  ;; Indicador en la mode line (segmento misc-info de doom-modeline): `!N'
  ;; sesiones esperando respuesta, `✓N' terminadas sin mirar; clic abre el
  ;; panel.  No muestra nada cuando ambas son cero.
  :init (claude-manager-mode-line-mode 1))

(eval-after-load "org"
  '(progn
     (setq org-log-done 'time
	   org-latex-compiler "xelatex")
     (org-babel-do-load-languages 'org-babel-load-languages '((plantuml . t)))
     
     ;; CHANGED: Use the variable provided by guix-config.el
     (setq org-plantuml-jar-path guix-plantuml-jar-path)))

(eval-after-load "go-ts-mode"
  '(progn
     (setq go-ts-mode-indent-offset 2)
     (add-hook 'before-save-hook #'eglot-format-buffer-on-save)))

(setq use-short-answers t)
(setq js-indent-level 2)

(global-set-key (kbd "C-M-i") 'completion-at-point)

(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(blink-cursor-mode -1)
(show-paren-mode 1)
(global-hl-line-mode 1)
(setq inhibit-startup-message t)
(set-fringe-mode 0)
(set-face-attribute 'fringe nil :foreground (face-foreground 'default) :background (face-background 'default))
(setq frame-resize-pixelwise t)
(add-hook 'window-setup-hook #'toggle-frame-maximized)
(add-to-list 'default-frame-alist '(undecorated . t))
(set-frame-font "Noto Sans Mono Medium 18" nil t)
;; Glifos del indicador de Claude Code (✢✳✶✻✽❯): fuente con métricas ≤ la base,
;; para que la línea no cambie de altura en cada fotograma.
(set-fontset-font t '(#x2700 . #x27BF) "DejaVu Sans Mono")

(custom-set-faces
'(flymake-note    ((t (:underline (:style line :color "#00aa00"))))) 
 '(flymake-error ((t (:underline (:style line :color "#ff0000")))))
 '(flymake-warning ((t (:underline (:style line :color "#ffa500"))))))

(setq make-backup-files nil
      create-lockfiles nil
      backup-by-copying t
      delete-old-versions t
      kept-new-versions 1
      kept-old-versions 2
      version-control t
      backup-directory-alist '((".*" . "~/.emacs.d/saves")))

(defun horellana/toggle-frame-transparency ()
  "Toggle transparency of the background (PGTK specific)."
  (interactive)
  (let ((alpha (frame-parameter nil 'alpha-background)))
    ;; Toggle between 100 and 90. If it's nil, assume it's 100.
    (set-frame-parameter
     nil 'alpha-background
     (if (or (not alpha) (= alpha 100))
	 99
       100))))

(horellana/toggle-frame-transparency)

(provide 'init)
