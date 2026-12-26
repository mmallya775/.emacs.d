;; Emacs setup  -*- lexical-binding: t; -*-

;; Must come before lsp-mode is loaded or compiled
(setenv "LSP_USE_PLISTS" "true")

;; Raise GC threshold during startup, then drop it back down
(setq gc-cons-threshold (* 100 1024 1024)
      read-process-output-max (* 1024 1024))

;; TODO: Make something that is not using hardcoded sdkman path
(setenv "JAVA_HOME" (expand-file-name "~/.sdkman/candidates/java/current"))

;; Hide the toolbar before the first frame is drawn
(push '(tool-bar-lines . 0) default-frame-alist)

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; Comment/uncomment this line to enable MELPA Stable if desired.  See `package-archive-priorities`
;; and `package-pinned-packages`. Most users will not need or want to do this.
;;(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(package-initialize)

;; Refresh contents only if the list is empty
(unless package-archive-contents
  (package-refresh-contents))

;; Automatically download and install any package specified using the use-package macro
(setq use-package-always-ensure t)

;;-------------------------------------------------------------------
;; Gets rid of the annoying ~ or # backup files when working with emacs
(setq make-backup-files nil)
;; Prompt to delete autosaves when killing buffers.
(setf kill-buffer-delete-auto-save-files t)

;; Hide the unnecessary stuff from projectile
;; (with-eval-after-load 'projectile
;;   ;; Ignore common Clojure/LSP tooling dirs everywhere
;;   (dolist (dir '(".clj-kondo" ".lsp" ".cache" ".cpcache" ".shadow-cljs"
;;                  ".idea" ".vscode" "node_modules" "target" "build"))
;;     (add-to-list 'projectile-globally-ignored-directories dir))

;;   ;; If you have specific files you want ignored:
;;   (dolist (file '(".lsp-session-v1" ".DS_Store"))
;;     (add-to-list 'projectile-globally-ignored-files file)))

;;----------------------------------------------------------------
;; Mac Specific Options, uncomment when using on macOS

;; Make Command (⌘) the Meta key
(setq mac-command-modifier 'meta)
;; Option (⌥) no longer acts as Meta
(setq mac-option-modifier 'none)

;;-----------------------------------------------------------

(use-package exec-path-from-shell
  :ensure t
  :demand t
  :init
  (setq exec-path-from-shell-arguments '("-l" "-i"))
  :config
  (exec-path-from-shell-initialize))
;;-------------------------------------------------------------------
;;; Emacs customizing

;;; Disabling tooltip mode and let lsp-ui show docs on hover
(tooltip-mode -1)

;;; Fullscreen stuff
;; (set-frame-parameter nil 'fullscreen 'fullboth)
;; (add-to-list 'default-frame-alist '(fullscreen . maximized))
;; Replace the default-frame-alist line with:
(add-to-list 'initial-frame-alist '(fullscreen . maximized))


;; Prevent Line Wrapping
(setq-default truncate-lines t)

;; Enable Line Numbers
(global-display-line-numbers-mode)


;; Suppress native compiler warnings
(setq native-comp-async-report-warnings-errors 'silent)
(setq compilation-display-buffer-action '(nil . "*compilation*"))

;;;; Append the homebrew installed stuffs into the exec-path
;;;; otherwise emacs wouldn't see lein or npm installed from homebrew

;; (let ((path (getenv "PATH")))
;;   (setenv "PATH" (concat "/home/linuxbrew/.linuxbrew/bin:" path))
;;   (setq exec-path (split-string (getenv "PATH") path-separator)))


;; Use 'exec-path-from-shell' package for reliable path handling on macOS
;; (use-package exec-path-from-shell
;;   :ensure t
;;   :init
;;   (setq exec-path-from-shell-variables '("PATH" "MANPATH"))
;;   (exec-path-from-shell-initialize))

(setq lsp-tramp-shell-executable "/bin/bash")
(setq tramp-encoding-shell "/bin/bash")
(setq shell-file-name "/bin/bash")
(setq explicit-shell-file-name "/bin/bash")
(setenv "SHELL" "/bin/bash")

(with-eval-after-load 'tramp
  (setq tramp-encoding-shell "/bin/bash")
  ;; Don't let TRAMP pick up Mac's zsh path
  (setq tramp-remote-shell "/bin/bash"))

(with-eval-after-load 'lsp-mode
  (lsp-register-client
   (make-lsp-client
    :new-connection (lsp-tramp-connection "clojure-lsp")
    :major-modes '(clojure-mode clojurescript-mode clojurec-mode)
    :remote? t
    :priority 10
    :server-id 'clojure-lsp-remote
    :multi-root t)))

;;Disable toolbar on top
;; (ns-toggle-toolbar nil)
(tool-bar-mode -1)

;; scroll one line at a time (less "jumpy" than defaults)

;; (setq mouse-wheel-scroll-amount '(3 ((shift) . 1))) ;; one line at a time
;; (setq mouse-wheel-progressive-speed nil) ;; don't accelerate scrolling
;; (setq mouse-wheel-follow-mouse 't) ;; scroll window under mouse
;; (setq scroll-step 1) ;; keyboard scroll one line at a time


;;;----------------------------------------------------------------

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(custom-enabled-themes '(catppuccin))
 '(custom-safe-themes
   '("c4df9006b9eb32599d758800a32f3487c2cdf13826084511783b47d419024af2"
     "03dd9f5ae4870f3b39bb73f568ea9487417dd9d1d488084f7de2e927c554d24d"
     "4550b33f1c7f1155cd35aa6fc9379dad21636a91c10a1de1b7732bcc0177d983"
     "374ba7157893123caaf89df302153ce57c16e4ad4b51f127b9306b80560a6a2d"
     "5e2b82d4d3c794cdc1d46fe2a6ca54efed4df7caaefa3e80d6f566a9a24bc881"
     "088cd6f894494ac3d4ff67b794467c2aa1e3713453805b93a8bcb2d72a0d1b53"
     "c9d837f562685309358d8dc7fccb371ed507c0ae19cf3c9ae67875db0c038632"
     "19d62171e83f2d4d6f7c31fc0a6f437e8cec4543234f0548bad5d49be8e344cd"
     "93011fe35859772a6766df8a4be817add8bfe105246173206478a0706f88b33d"
     "e8bd9bbf6506afca133125b0be48b1f033b1c8647c628652ab7a2fe065c10ef0"
     "bb18b6d5982beeb76a37ced9211e972f84e8e76af9579456aa8cef794ae0bcb9"
     "b8719ba8ddfa912c98d876d5cc530c13bd6589e34b617093848e492aabe2a2dd"
     "2dd2fe7575d76094652d9e04de604db1cd1cdf1582e1494bc646b2a6e402afb0"
     "e0fbe5caa6e602975e59cdd381c9773a670a864dd7bb7bf2345414856148098b"
     "4f1641913dd7705f03f5b3271a570d5b4289bdd974665b8919164f2e43799fbd"
     "01f347a923dd21661412d4c5a7c7655bf17fb311b57ddbdbd6fce87bd7e58de6"
     "d97ac0baa0b67be4f7523795621ea5096939a47e8b46378f79e78846e0e4ad3d"
     "be551d30fbecf76a401a021d5161f7d1b0c9153eb6c9ab8e3d40564ce649315f"
     "2b0fcc7cc9be4c09ec5c75405260a85e41691abb1ee28d29fcd5521e4fca575b"
     "1d18bef9d0e1b7f30a3290c48fdc52465bdca62564e404c1019bb1fcc8cb0c27"
     "eeaa104f99d641c8be210d3555eba029756d5dc7a2f9a342af526045c3a82c60"
     "acd363510d3e4b638db178783bde3d4492574c0f5c889f845251949f43567d16"
     "7d9c94cc1edddc6162c89c85bbdeed14e5b93a21ec83a55710d6a501bf295cf7"
     "7c0179ef765b9bf1d79612235236d29eebcaca9b4a287ff802959ed20db154b6"
     "05f1ee9db2c66cd715ab6d36ff949386c47dfff91a7df1f203d015b3ea304dbb"
     "8bffaccb8930a5e9e519485c0ed7e13cf4af4c86cda1e62c6d0bc597329776e9"
     "166a2faa9dc5b5b3359f7a31a09127ebf7a7926562710367086fcc8fc72145da"
     "615d8f3208b19161ada77e155beaca0678a35abb182ceae87e26660ecbca04d5"
     "7fea145741b3ca719ae45e6533ad1f49b2a43bf199d9afaee5b6135fd9e6f9b8"
     "967c23e9ba179b80560774419f081df22e7674aac23c5c550b817e4a1ce7d058"
     "749a7bb14efeb8b6c9b251c7a771ab7de500b247eb35f69bfccbdfca27e0602c"
     "6a95b0faf6cee6adfda34cdfadb2fed6f4157a1d49aabef8cc9b94c187d69a1d"
     "dc8d63cd0514d058bdf34774163709834519350c1a80dc04deaa58085a8810a5"
     "6965a903ced31bd58caddb7e7035aadc47f8b0a5c57f246b698be2dfdfed2c4e"
     "720838034f1dd3b3da66f6bd4d053ee67c93a747b219d1c546c41c4e425daf93"
     "0325a6b5eea7e5febae709dab35ec8648908af12cf2d2b569bedc8da0a3a81c1"
     "7771c8496c10162220af0ca7b7e61459cb42d18c35ce272a63461c0fc1336015"
     "1f292969fc19ba45fbc6542ed54e58ab5ad3dbe41b70d8cb2d1f85c22d07e518"
     "f0ddff48ec78dec9ac9ea3236e7208ef58a86d445207a674523c0eba8e9743b0"
     "d10c58f4a53b7d4760022fdf67734865c290e40ef5dfa597a653e14b810a7d07"
     "8c7e832be864674c220f9a9361c851917a93f921fedb7717b1b5ece47690c098"
     "10e330880269244ae45ae9e02fe6f55766da9e15036e7c7f07d7ce228195deb5"
     "516ec39655c85f346393f5d93e0f03602b6bfc33335bf2fd673016c9c4cdc69e"))
 '(package-selected-packages
   '(all-the-icons all-the-icons-dired auto-package-update blacken
		   browse-kill-ring cape catppuccin-theme cider
		   cider-eval-sexp-fu cider-hydra clang-format
		   clj-refactor clojure-mode
		   clojure-mode-extra-font-locking cmake-font-lock
		   cmake-ide cmake-mode consult consult-lsp corfu
		   corfu-terminal dap-mode dashboard deadgrep direnv
		   docker docker-compose-mode dockerfile-mode
		   doom-modeline doom-themes dune ef-themes
		   eval-sexp-fu exec-path-from-shell expand-region
		   flycheck git-gutter git-gutter-fringe go-mode jtsx
		   kind-icon ligature lsp-mode lsp-pyright
		   lsp-treemacs lsp-ui magit magit-delta magit-todos
		   marginalia monokai-pro-theme monokai-theme
		   multiple-cursors orderless org-roam paredit
		   paren-face prettier projectile py-isort
		   python-docstring pyvenv rainbow-delimiters rustic
		   smartparens solarized-theme surround symbol-overlay
		   toml-mode transpose-frame treemacs
		   treemacs-icons-dired treemacs-magit
		   treemacs-projectile tuareg undo-tree utop vertico
		   vterm vterm-toggle yasnippet yasnippet-snippets
		   zenburn-theme))
 '(safe-local-variable-values
   '((eval define-clojure-indent (l/matcha '(1 (:defn)))
	   (l/matche '(1 (:defn)))
	   (p.types/def-abstract-type '(1 (:defn)))
	   (p.types/defprotocol+ '(1 (:defn)))
	   (p.types/defrecord+ '(2 nil nil (:defn)))
	   (p.types/deftype+ '(2 nil nil (:defn)))
	   (p/def-map-type '(2 nil nil (:defn)))
	   (p/defprotocol+ '(1 (:defn)))
	   (p/defrecord+ '(2 nil nil (:defn)))
	   (p/deftype+ '(2 nil nil (:defn)))
	   (tools.macro/macrolet '(1 ((:defn)) :form)))
     (eval put 'mu/defn 'clojure-doc-string-elt 2)
     (eval put 'mr/def 'clojure-doc-string-elt 2)
     (eval put 'mi/define-batched-hydration-method
	   'clojure-doc-string-elt 3)
     (eval put 'mi/define-simple-hydration-method
	   'clojure-doc-string-elt 3)
     (eval put 'methodical/defmulti 'clojure-doc-string-elt 2)
     (eval put 'methodical/defmethod 'clojure-doc-string-elt 3)
     (eval put 'p.types/defprotocol+ 'clojure-doc-string-elt 2)
     (eval put 's/defn 'clojure-doc-string-elt 2)
     (eval put 'setting/defsetting 'clojure-doc-string-elt 2)
     (eval put 'defsetting 'clojure-doc-string-elt 2)
     (eval put 'api.macros/defendpoint 'clojure-doc-string-elt 3)
     (eval put 'define-premium-feature 'clojure-doc-string-elt 2)
     (ftf-project-finders ftf-get-top-git-dir)
     (whitespace-line-column . 118)
     (eval progn
	   (make-variable-buffer-local
	    'cider-jack-in-nrepl-middlewares)
	   (add-to-list 'cider-jack-in-nrepl-middlewares
			"shadow.cljs.devtools.server.nrepl/middleware")))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )


;;;------------------------------------------------------------
;; Add Cider for Clojure(script)

(use-package cider
  :ensure t
  :config
  (define-key cider-mode-map (kbd "C-M-x") 'cider-eval-dwim)
  (setq cider-repl-use-pretty-printing t)
  (setq cider-repl-wrap-history t)
  (setq cider-repl-history-size 3000)
  (setq cider-repl-use-clojure-font-lock t)
  (setq cider-repl-result-prefix ";; => ")
  (setq cider-repl-history-file "~/.cider-repl-history")
  (setq cider-eval-spinner-type 'vertical-breathing))


(use-package clojure-mode
  :ensure t
  :mode ("\\.bb\\'" . clojure-mode)
  :interpreter ("bb" . clojure-mode)
  :init
  (setq clojure-insert-namespace-template nil)
  :config
  (setq clojure-indent-style 'always-indent)
  (define-clojure-indent
   (reg-sub '(1))
   (reg-event-db '(1))
   (reg-event-fx '(1))
   (reg-fx '(1))
   (reg-cofx '(1))))

;;<> Better sexp evals

(use-package eval-sexp-fu
  :ensure t
  :custom
  (eval-sexp-fu-flash-duration 0.5))

;;<> Extra font locking
(use-package clojure-mode-extra-font-locking
  :ensure t)


;;; -------------------------------------------------------------
;;;; CLJ Refactor

(use-package clj-refactor
  :ensure t
  :hook (clojure-mode . clj-refactor-mode)
  :init
  (setq cljr-add-ns-to-blank-clj-files nil)
  (cljr-add-keybindings-with-prefix "C-c C-r"))

;;--------------------------------------------------------------------------------
;; LSP Mode setup

(use-package lsp-mode
  :ensure t
  :commands lsp
  :init
  ;; set prefix for lsp-mode commands
  (setq lsp-keymap-prefix "C-c l"
	;; company-minimum-prefix-length 1
	lsp-headerline-breadcrumb-enable-diagnostics nil
	lsp-headerline-breadcrumb-icons-enable nil
	lsp-enable-snippet nil
	lsp-enable-indentation nil  ; was t: let clojure-mode handle indent
	lsp-file-watch-threshold 5000
	lsp-completion-no-cache nil
	;; lsp-enable-file-watchers t
	lsp-idle-delay 0.1
	lsp-headerline-breadcrumb-enable t
	lsp-signature-auto-activate nil
	lsp-completion-provider :none
	lsp-completion-enable-additional-text-edit t
        lsp-enable-completion-at-point t)
  :config
  (setq gc-cons-threshold (* 100 1024 1024)
                read-process-output-max (* 1024 1024))

  (define-key lsp-mode-map (kbd "C-c l r") #'lsp-workspace-restart)
  
  (setq lsp-file-watch-ignored-directories
	'("[/\\\\]\\.shadow-cljs\\'" "[/\\\\]\\.git\\'" "[/\\\\]\\.hg\\'" "[/\\\\]\\.bzr\\'" "[/\\\\]_darcs\\'" "[/\\\\]\\.svn\\'" "[/\\\\]_FOSSIL_\\'" "[/\\\\]\\.idea\\'" "[/\\\\]\\.ensime_cache\\'" "[/\\\\]\\.eunit\\'" "[/\\\\]node_modules" "[/\\\\]\\.fslckout\\'" "[/\\\\]\\.tox\\'" "[/\\\\]dist\\'" "[/\\\\]dist-newstyle\\'" "[/\\\\]\\.stack-work\\'" "[/\\\\]\\.bloop\\'" "[/\\\\]\\.metals\\'" "[/\\\\]target\\'" "[/\\\\]\\.ccls-cache\\'" "[/\\\\]\\.vscode\\'" "[/\\\\]\\.deps\\'" "[/\\\\]build-aux\\'" "[/\\\\]autom4te.cache\\'" "[/\\\\]\\.reference\\'" "[/\\\\]\\.lsp\\'" "[/\\\\]\\.clj-kondo\\'" "[/\\\\]\\.cpcache\\'" "[/\\\\]bin/Debug\\'" "[/\\\\]obj\\'"))
  :custom
        (lsp-gopls-staticcheck t)   ;; enable extra analysis
        (lsp-gopls-complete-unimported t)
        (lsp-gopls-use-placeholders t)
	(lsp-clients-clangd-args
	 '("--header-insertion=never"
	   "--cross-file-rename"
	   "--clang-tidy"
	   "--completion-style=detailed"))
	(lsp-clojure-custom-settings 
            '(:dependency-scheme "jar"
              :show-docs-arity-on-same-line? t))
  :hook ((clojure-mode . lsp)
          (clojurescript-mode . lsp)
          (clojurec-mode . lsp)
          (lisp-mode . lsp)
          (go-mode . lsp)
          (rustic-mode . lsp)
          (c-mode . lsp)
          (c++-mode . lsp)
          (cmake-mode . lsp)
          (jtsx-jsx-mode . lsp)
          (jtsx-tsx-mode . lsp)
          (jtsx-typescript-mode . lsp)))
   ;; :hook ((clojure-mode . lsp)
   ;; 	       (clojurescript-mode . lsp)
   ;;             (clojurec-mode . lsp)
   ;;             (lisp-mode . lsp)
   ;; 	       (go-mode . lsp)
   ;; 	       (rustic-mode . lsp)
   ;; 	       (c-mode . lsp)
   ;; 	       (c++-mode . lsp)
   ;; 	       (cmake-mode . lsp))

;; Disables the auto namespace so that the lsp takes care of it. Otherwise leading to two
;; namespace declarations
;; (with-eval-after-load 'clojure-mode
;;   (remove-hook 'clojure-mode-hook #'clojure-insert-ns-template))


;;<> LSP UI for improved references
(use-package lsp-ui
  :ensure t
  :after lsp-mode
  :hook (lsp-mode . lsp-ui-mode) ;; always enable lsp-ui with lsp-mode
  :bind (("C-c r" . lsp-ui-peek-find-references))
  :custom
  (lsp-ui-doc-enable t)
  (lsp-ui-peek-enable t)
  (lsp-ui-sideline-enable t)
  (setq lsp-headerline-breadcrumb-enable-icons t))

;;<> Headerline icons
(use-package lsp-treemacs
  :ensure t
  :after lsp-mode
  :config
  ;; Enable the breadcrumb with icons
  (lsp-headerline-breadcrumb-mode))


;;;------------------------------------------------------------
;; Paredit for parens

(use-package paredit
  :ensure t
  :init
  (add-hook 'emacs-lisp-mode-hook #'enable-paredit-mode)
  (add-hook 'clojure-mode-hook #'enable-paredit-mode)
  (add-hook 'clojurescript-mode-hook #'enable-paredit-mode)
  (add-hook 'lisp-mode-hook #'enable-paredit-mode)
  :bind (:map paredit-mode-map
              ("M-<right>" . paredit-forward-slurp-sexp)
              ("M-<left>" . paredit-forward-barf-sexp)
              ("C-M-<left>" . paredit-backward-slurp-sexp)
              ("C-M-<right>" . paredit-backward-barf-sexp)))



;;;------------------------------------------------------------
;; Company mode for the suggestions and completions (apparently corfu is better so commenting this out 2026-03-13)

;; (use-package company
;;   :ensure t
;;   :init
;;   ;; The :init keyword is for code that needs to run before the package is loaded.
;;   ;; We can enable global-company-mode here, as it's a very light operation.
;;   (global-company-mode 1)
;;   :custom
;;   ;; ;; Disabling the grammar autocomplete
;;   ;; (company-backends '(
;;   ;;                     (company-lsp company-yasnippet company-capf)
;;   ;;                     ))
;;   ;; The :custom keyword is perfect for setting variables
;;   (company-idle-delay 0)
;;   (company-minimum-prefix-length 1)
;;   (company-tooltip-align-annotations t)
;;   (company-selection-wrap-around t)
;;   (company-show-numbers t)
;;   (company-dabbrev-downcase nil)
;;   (company-require-match nil)
;;   :config
;;   ;; The :config keyword runs after the package has been loaded.
;;   ;; This is where you put package-specific function calls and keybindings.
;;   (when (fboundp 'company-tng-configure-default)
;;     (company-tng-configure-default))
;;   :bind
;;   ;; The :bind keyword provides a clean, declarative way to set keybindings.
;;   (:map company-active-map
;;         ("C-n" . company-select-next)
;;         ("C-p" . company-select-previous)
;;         ("<tab>" . company-complete-selection)
;;         ("TAB" . company-indent-or-complete-common)
;;         ("C-s" . company-filter-candidates)
;;         ("C-d" . company-show-doc-buffer))
;;   (:map global-map
;;         ("M-/" . company-complete)))

;; ;;;!!! Experimental stuff for better sorting and fuzziness
;; (use-package prescient
;;   :ensure t
;;   :config
;;   (prescient-persist-mode 1))

;; (use-package company-prescient
;;   :ensure t
;;   :config
;;   (company-prescient-mode 1))

;; ;;<> Better UI for company mode
;; (use-package company-box
;;   :hook (company-mode . company-box-mode))

;; ------------------------------------------------------------
;; CORFU - modern in-buffer completion
;; ------------------------------------------------------------

(use-package corfu
  :ensure t
  :custom
  (corfu-auto t)                    ;; auto popup
  (corfu-auto-delay 0.15)           ;; [CHANGED] was 0.1
  (corfu-auto-prefix 2)             ;; [CHANGED] was 1 (popup after every single char was noisy)
  (corfu-cycle t)                   ;; wrap around candidates
  (corfu-preselect 'prompt)         ;; don't auto-select first candidate
  (corfu-quit-no-match 'separator)  ;; quit if no match
  (corfu-scroll-margin 3)
  :bind (:map corfu-map
              ("C-n"       . corfu-next)
              ("C-p"       . corfu-previous)
              ;; [CHANGED] "tab-and-go": TAB/S-TAB cycle candidates, RET inserts,
              ;; or just keep typing to accept the selected one.
              ;; Was: ("<tab>" . corfu-insert), which quit when nothing was selected.
              ("TAB"       . corfu-next)
              ([tab]       . corfu-next)
              ("S-TAB"     . corfu-previous)
              ([backtab]   . corfu-previous)
              ("C-g"       . corfu-quit))
              ;; [REMOVED] ("M-d" . corfu-show-documentation)
              ;; That command no longer exists. M-d now falls through to
              ;; corfu-popupinfo-toggle (from corfu-popupinfo-mode).
  :init
  (global-corfu-mode)
  (corfu-popupinfo-mode)
  (corfu-history-mode)
  :config
  (setq corfu-popupinfo-delay '(0.5 . 0.2)))

(use-package savehist
  :ensure nil
  :init
  (savehist-mode)
  :config
  (add-to-list 'savehist-additional-variables 'corfu-history))

;; Corfu in terminal (if you ever use Emacs -nw)
(use-package corfu-terminal
  :ensure t
  :unless (display-graphic-p)
  :config
  (corfu-terminal-mode +1))

;; Icons in the popup (replaces company-box icons)
(use-package kind-icon
  :ensure t
  :after corfu
  :custom
  (kind-icon-default-face 'corfu-default)
  (kind-icon-blend-background nil)
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

;; Cape - completion-at-point extensions (feeds extra sources into corfu)
;; Gives you file path completion, dabbrev, etc. on top of LSP
(use-package cape
  :ensure t
  :init
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-keyword)
  :bind ("M-/" . cape-dabbrev))  ;; preserves your muscle memory for M-/

;; ---------------------------------------------------------------------------
;; Flycheck for syntax checking on the fly

(use-package flycheck
  :ensure t
  :init
  (global-flycheck-mode)
  :custom
  (flycheck-check-syntax-automatically '(save idle-change mode-enabled new-line))
  (flycheck-idle-change-delay 0.5))

;; ;;<> clj-kondo support for flycheck

;; (use-package flycheck-clj-kondo
;;   :ensure t
;;   :after flycheck)


;;; ----------------------------------------------------------------------
;; Snippet related stuff

(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode 1))

(use-package yasnippet-snippets
  :ensure t)

;;; -------------------------------------------------------------------------
;;; Completion frameworks

(use-package vertico
  :ensure t
  :init
  (vertico-mode))

;;<> For better matching
(use-package orderless
  :ensure t
  :custom
  ;; Enable a completion style that allows for out-of-order,
  ;; space-separated fuzzy matching.
  (completion-styles '(orderless basic))
  ;; Fallback to basic completion if orderless doesn't find a match.
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles . (partial-completion)))))
  )

;;<> Adds annotations
(use-package marginalia
  :ensure t
  :after vertico
  :init
  ;; Turn on Marginalia, which provides annotations in the minibuffer.
  (marginalia-mode))


(use-package consult
  :ensure t
  :bind
  (("C-x b" . consult-buffer)
   ("C-x C-b" . consult-buffer)
   ("C-c s r" . consult-ripgrep)
   ("M-i" . consult-imenu)
   ("M-I" . consult-imenu-multi)))


;;;; --------------------------------------------------------------------------
;;; Magit to handle git stuff
(use-package magit
  :ensure t
  :bind
  ("C-x g" . magit-status))

;; <> Syntax aware diffs
(use-package magit-delta
  :ensure t
  :hook (magit-mode . magit-delta-mode))


;;; -------------------------------------------------------------------------
;; Which key package for keymaps
(use-package which-key
  :ensure t
  :config
  (which-key-mode +1))


;;;; --------------------------------------------------------------------------
;; Better icons

(use-package all-the-icons
  :ensure t)

(use-package all-the-icons-dired
  :ensure t
  :hook (dired-mode . all-the-icons-dired-mode)
  :config
  (all-the-icons-dired-mode))


;;;; ------------------------------------------------------------------------
;;;; Doom modeline

(line-number-mode 1)
(column-number-mode 1)
(display-battery-mode 1)

(use-package doom-modeline
  :ensure t
  :init
  (doom-modeline-mode 1)
  :custom
  (doom-modeline-height 25)
  (doom-modeline-major-mode-icon t)
  (doom-modeline-enable-word-count t)
  (doom-modeline-buffer-file-name-style 'file-name-with-project))



;;;;; ----------------------------------------------------------------------
;;;; Projectile

(use-package projectile
  :ensure t
  :diminish projectile-mode
  :config
  (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
  (projectile-mode +1))




;;;; -------------------------------------------------------------------------
;; Add treemacs for better navigation

(use-package treemacs
  :ensure t
  :defer t
  :bind
  (("C-c t" . treemacs)) ;; Toggle Treemacs
  :config
  ;; Optional quality-of-life tweaks
  (setq treemacs-width  40) ;; default width (change as desired)
  (setq treemacs-follow-after-init t)
  (setq treemacs-is-never-other-window t)
  (setq treemacs-recenter-after-file-follow t
        treemacs-recenter-after-tag-follow  t
        treemacs-is-never-other-window     nil))


(use-package treemacs-projectile    ;; Optional, if you use Projectile
  :after (treemacs projectile)
  :ensure t)


(use-package treemacs-magit         ;; Optional: integration with Magit
  :after (treemacs magit)
  :ensure t)

(use-package treemacs-icons-dired
  :after (treemacs dired)
  :ensure t
  :config
  (treemacs-icons-dired-mode))

;;;; -----------------------------------------------------------------------
;;; Format on save using LSP


(defun my/clojure-lsp-format ()
  (when (and (derived-mode-p 'clojure-mode)
             (bound-and-true-p lsp-mode))
    (ignore-errors (lsp-format-buffer))))
;; Uncomment if you want auto-format:
;; (add-hook 'before-save-hook #'my/clojure-lsp-format)

(global-set-key (kbd "C-c f") #'my/clojure-lsp-format)



;;; -----------------------------------------------------------------------
;; Transpose buffers for easier buffer movements along window

(use-package transpose-frame
  :ensure t
  :bind ("C-x t" . transpose-frame))




;;; ---------------------------------------------------------------------
;;; Git gutter

(use-package git-gutter
  :ensure t
  :hook (prog-mode . git-gutter-mode)
  :config
  (setq git-gutter:update-interval 5))

(use-package git-gutter-fringe
  :ensure t
  :config
  (define-fringe-bitmap 'git-gutter-fr:added [224] nil nil '(center repeated))
  (define-fringe-bitmap 'git-gutter-fr:modified [224] nil nil '(center repeated))
  (define-fringe-bitmap 'git-gutter-fr:deleted [128 192 224 240] nil nil 'bottom))



;; -------------------------------------------------------------------
;; A better dashboard for emacs

;; (use-package dashboard
;;   :ensure t
;;   :after all-the-icons
;;   :config
;;   (dashboard-setup-startup-hook)
;;   (setq dashboard-items '((recents  . 5)
;;                            (projects . 5)
;;                            (bookmarks . 5)
;; 			   (agenda . 5)))
;;   (setq dashboard-startup-banner 'logo)
;;   (setq dashboard-center-content t)
;;   (setq dashboard-vertically-center-content t)
;;   (setq dashboard-icon-type 'nerd-icons)
;;   (setq dashboard-set-heading-icons t)
;;   (setq dashboard-set-file-icons t)
;;   (setq dashboard-show-shortcuts t))
(use-package dashboard
  :ensure t
  :after nerd-icons
  :init
  (setq dashboard-startup-banner 'logo            ; or your image path
        dashboard-banner-logo-title "Welcome to Emacs!"
        dashboard-center-content t
        dashboard-vertically-center-content t
        dashboard-items '((projects . 10)
                          (recents  . 6))
        dashboard-projects-backend 'projectile
        dashboard-display-icons-p t
        dashboard-icon-type 'nerd-icons
        dashboard-set-heading-icons t
        dashboard-set-file-icons t
        dashboard-show-shortcuts t
        dashboard-set-init-info t                 ; "N packages loaded in X seconds"
        dashboard-set-footer t
        dashboard-footer-icon (nerd-icons-sucicon "nf-custom-emacs"
                                                  :face 'font-lock-keyword-face))

  ;; Order of the sections on the page
  (setq dashboard-startupify-list
        '(dashboard-insert-banner
          dashboard-insert-newline
          dashboard-insert-banner-title
          dashboard-insert-newline
          dashboard-insert-navigator
          dashboard-insert-newline
          dashboard-insert-init-info
          dashboard-insert-items
          dashboard-insert-newline
          dashboard-insert-footer))

  ;; The [Homepage] [Update] [Restart] row
  (setq dashboard-navigator-buttons
        `(((,(nerd-icons-mdicon "nf-md-github" :height 1.1)
            "Homepage" "Open the dashboard homepage"
            (lambda (&rest _) (browse-url "https://github.com/emacs-dashboard/dashboard")))
           (,(nerd-icons-mdicon "nf-md-update" :height 1.1)
            "Update" "Update packages"
            (lambda (&rest _) (auto-package-update-now)))
           (,(nerd-icons-mdicon "nf-md-restart" :height 1.1)
            "Restart" "Restart Emacs"
            (lambda (&rest _) (restart-emacs))))))
  :config
  (dashboard-setup-startup-hook))


;;; --------------------------------------------------------------------
;;; Docker container management

(use-package dockerfile-mode
  :ensure t
  :mode ("Dockerfile\\'" . dockerfile-mode))

;; (use-package docker-compose-mode
;;   :ensure t
;;   :mode ("docker-compose\\.yml\\'" . docker-compose-mode))


(use-package docker
  :ensure t
  :bind ("C-c d" . docker))



;;;; -------------------------------------------------------------------
;;; Rainbow Parens

(use-package rainbow-delimiters
  :ensure t
  :hook
  (prog-mode . rainbow-delimiters-mode))


;;; Themes

(use-package doom-themes
  :ensure t)

;;;; ---------------------------------------------------------------
;; Autoupdate packages

(use-package auto-package-update
  :ensure t
  :config
  (setq auto-package-update-delete-old-versions t
        auto-package-update-interval 7) 
  (auto-package-update-maybe))


;;;;; ----------------------------------------------------------------
;;; Adjust font for a bigger screen

;;(set-face-attribute 'default nil :font "Monospace-15")




;;; -----------------------------------------------------------------
;; Org mode config

(use-package org
  :config
  (setq org-log-done 'time))

;; -----------------------------------------------------------------
;; Surrounding like vim surround

(use-package surround
  :ensure t
  :bind-keymap ("M-8" . surround-keymap))


;;-----------------------------------------------------------------
;; Consult LSP for navigation
(use-package consult-lsp
  :ensure t
  :after lsp-mode
  :bind (("C-c l s" . consult-lsp-symbols)))


;; ---------------------------------------------------------------
;; Hydra stuff

(use-package hydra
  :ensure t
  :config
  (defhydra hydra-expand-region (:hint nil)
    "
^Expand Region^
---------------------------------------------------------
  _+_: expand     _-_: contract     _q_: quit
"
    ("+" er/expand-region)
    ("-" er/contract-region)
    ("q" nil :color red)))

(use-package cider-hydra
  :ensure t
  :hook (clojure-mode . cider-hydra-mode))

;; Flash the evaluated form (eval-sexp-fu alone doesn't hook into CIDER evals)
(use-package cider-eval-sexp-fu
  :ensure t
  :after (cider eval-sexp-fu))



;; --------------------------------------------------------------
;; Nice ef-themes

(use-package ef-themes
  :ensure t)



;; ------------------------------------------------------------
;; Highlight current line

(use-package hl-line
  :hook (after-init . global-hl-line-mode))


;;-------------------------------------------------------------
;; winner mode for window layout recovery
(use-package winner
  :config
  (winner-mode 1))


;;------------------------------------------------------------
;; Expand region for better region selection in clojure

(use-package expand-region
  :ensure t
  :bind
  ;; Entry point: Control-Meta-Space (easy on German Mac layout)
  ("C-M-SPC" . hydra-expand-region/body))




;; ==============================================================
;; A bit of golang stuff below

;; Major mode for Go
(use-package go-mode
  :ensure t
  :hook ((before-save . gofmt-before-save)
	  (go-mode . (lambda ()
                      (setq tab-width 4)
                      (setq indent-tabs-mode t))))
  :config
  ;; Use goimports instead of gofmt if available
  (setq gofmt-command "goimports"))


;; (use-package gotest
;;   :ensure t
;;   :after go-mode
;;   :bind (:map go-mode-map
;;               ("C-c t t" . go-test-current-test)
;;               ("C-c t f" . go-test-current-file)
;;               ("C-c t p" . go-test-current-project)))

(with-eval-after-load 'dap-mode
  (require 'dap-dlv-go))

;; Smartparens for selected languages
(use-package smartparens
  :ensure t
  :hook ((go-mode . smartparens-mode)
	 (rustic-mode . smartparens-mode)
	 (c++-mode . smartparens-mode)
	 (c-mode . smartparens-mode)
	 (cmake-mode . smartparens-mode)
	 (python-mode . smartparens-mode)
	 (tuareg-mode . smartparens-mode))
  :config
  (require 'smartparens-config))


;; (use-package spacemacs-theme
;;   :ensure t
;;   :defer t
;;   :init (load-theme 'spacemacs-dark t))


(use-package catppuccin-theme
  :ensure t
  :config
  ;; Choose one of the available flavors: 'latte, 'frappe, 'macchiato, or 'mocha
  (setq catppuccin-flavor 'mocha)
  (load-theme 'catppuccin t))



;; ==============================================================
;; Rust programming setup

(use-package rustic
  :ensure t
  :config
  ;; Use rust-analyzer with lsp-mode
  (setq rustic-lsp-client 'lsp)
  ;; Format on save
  (setq rustic-format-on-save t)
  (setq lsp-inlay-hint-enable t)
  ;; Faster completions
  (setq lsp-idle-delay 0.5
        lsp-rust-analyzer-server-display-inlay-hints t
        lsp-rust-analyzer-cargo-watch-command "clippy")
  ;; Better rust-analyzer settings
  (setq lsp-rust-analyzer-display-chaining-hints t
	lsp-rust-analyzer-display-parameter-hints t
	lsp-rust-analyzer-display-closure-return-type-hints t
	lsp-rust-analyzer-display-lifetime-elision-hints-enable "skip_trivial"
	lsp-rust-analyzer-cargo-watch-enable t
	lsp-rust-analyzer-proc-macro-enable t
	lsp-rust-analyzer-experimental-proc-attr-macros t
	lsp-rust-analyzer-import-enforce-granularity t
	lsp-rust-analyzer-import-prefix "by_self")
  ;; inline error display
  (setq lsp-ui-sideline-show-diagnostics t
	lsp-ui-sideline-show-hover nil ;; hover noise gets old fast
	lsp-ui-sideline-show-code-actions nil)
  (setq rustic-cargo-run-use-comint t)
  (setq rustic-format-display-method 'ignore)
  )

(with-eval-after-load 'dap-mode
  (require 'dap-cpptools))

;;--------------------------------------------------------------------
;; Highlighting for toml files

(use-package toml-mode
  :ensure t
  :mode ("\\.toml\\'" . toml-mode))


;; ==============================================================

;; CMake mode for CMakeLists.txt and *.cmake
(use-package cmake-mode
  :ensure t
  :mode (("CMakeLists\\.txt\\'" . cmake-mode)
         ("\\.cmake\\'" . cmake-mode)))

;; Optional: CMake font-lock and extras
(use-package cmake-font-lock
  :ensure t
  :hook (cmake-mode . cmake-font-lock-activate))

;; LSP mode integration for C++
;; (use-package lsp-mode
;;   :ensure t
;;   :hook ((c++-mode . lsp)
;;          (c-mode . lsp)
;;          (cmake-mode . lsp))
;;   :custom
;;   (lsp-clients-clangd-args
;;    '("--header-insertion=never"
;;      "--cross-file-rename"
;;      "--clang-tidy"
;;      "--completion-style=detailed"))
;;   :config
;;   (setq lsp-prefer-flymake nil))

;; LSP UI (already loaded for other languages)
;; Will automatically enhance C++ hover docs, references, etc.

;; Company mode completions (already active globally)

;; ==============================================================
;; CMake project building and running

(use-package cmake-ide
  :ensure t
  :config
  (cmake-ide-setup)
  ;; Optional: automatically run cmake when opening a CMakeLists.txt
  (setq cmake-ide-run-cmake t))

;; ==============================================================
;; Code formatting

(use-package clang-format
  :ensure t
  :bind (("C-c C-f" . clang-format-buffer)
         ;; [CHANGED] was "C-c f", which silently overwrote your
         ;; my/clojure-lsp-format binding. Now on capital F.
         ("C-c F" . clang-format-region))
  :hook ((c-mode c++-mode) . (lambda ()
                               (add-hook 'before-save-hook
                                         'clang-format-buffer nil t))))


(defun cmake-run ()
  "Automatically configure, build, and run the main executable for a CMake project."
  (interactive)
  (let* ((default-directory (locate-dominating-file buffer-file-name "CMakeLists.txt"))
         (build-dir (expand-file-name "build" default-directory))
         (cmake-cmd (format "cmake -S %s -B %s" default-directory build-dir))
         (build-cmd (format "cmake --build %s" build-dir))
         (exe (car (directory-files build-dir t "^[^.]+" t))) ;; first file (usually executable)
         (run-cmd (if (and exe (file-executable-p exe))
                      (format "%s" exe)
                    (format "echo 'No executable found in %s'" build-dir)))
         (full-cmd (format "%s && %s && %s" cmake-cmd build-cmd run-cmd)))
    (compile full-cmd)))


;; ==========================================================================
;; Fira code font
(set-face-attribute 'default nil
  :family "FiraCode Nerd Font"
  :height 120)


(use-package ligature
  :ensure t
  :config
  ;; Enable ligatures in programming modes
  (ligature-set-ligatures 'prog-mode
    '("www" "**" "***" "**/" "*>" "*/" "\\\\" "\\\\\\"
      "{-" "-}" "::" ":::" ":=" "!!" "!=" "!==" "-}"
      "--" "---" "-->" "->" "->>" "-<" "-<<" "-~"
      "#{" "#[" "##" "###" "####" "#(" "#?" "#_" "#_("
      ".-" ".." "..." ".?" ".=" ".-" ".*"
      "\\\\" "\\\\\\" "\\/" "\\/-" "\\->"
      "/*" "*/" "/**" "//" "///" "//$"
      "==" "===" "=>" "=>>" "=/=" "=!=" "=>" ">=" ">-" ">=>" ">>" ">>-" ">>=" ">>>"
      "<$>" "<$" "<$$" "<*" "<*>" "<+>" "<-" "<--" "<->" "<!--" "<-->" "<=" "<==" "<=>" "<=<" "<>" "<<" "<<-" "<<=" "<<<"
      "<~" "<~~" "</" "</>" "</" "</>" "<|" "<|>" "<||" "<||>" "<:" "<::" "<:::"
      "</" "</>" "<!--" "<!" "<-!" "<->" "<-~" "<~" "<~~" "<$" "<$$" "<+>" "<*>"))
  (global-ligature-mode t))


;; === =======
;; Nice parens highlight
;; (use-package highlight-parentheses
;;   :ensure t
;;   :hook ((clojure-mode clojurescript-mode emacs-lisp-mode) . highlight-parentheses-mode)
;;   :config
;;   ;; Strong visible face - override theme
;;   (set-face-attribute 'highlight-parentheses-highlight nil
;;                       :weight 'bold
;;                       :underline t
;;                       :background "#3a3f5a")
;;   )

(use-package paren-face
  :ensure t
  :hook (prog-mode . paren-face-mode))

(show-paren-mode 1)
(setq show-paren-style 'parenthesis)

(set-face-attribute 'show-paren-match nil
                    :weight 'ultra-bold
                    :background "#3a3f5a"
                    :foreground "#ffffff"
                    :underline t)


;; Nice markdown stuff
;; -------------------------------
;; Markdown
(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode)
         ("README\\.md\\'" . gfm-mode))
  :init
  ;; Use GitHub-flavored markdown for README.md by default
  (setq markdown-command "pandoc"))


;; Nice python stuff
;; (use-package lsp-pyright
;;   :ensure t
;;   :custom (lsp-pyright-langserver-command "pyright") ;; or basedpyright
;;   :hook (python-mode . (lambda ()
;;                           (require 'lsp-pyright)
;;                           (lsp))))  ; or lsp-deferred



(use-package blacken
  :ensure t
  :hook (python-mode . blacken-mode)
  :custom
  (blacken-line-length 88))

(use-package py-isort
  :ensure t
  :hook (before-save . py-isort-before-save))

;; --- Virtualenv management -------------------------------------
;; Auto-activate venv when you enter a project (works great with projectile)
(use-package pyvenv
  :ensure t
  :config
  (pyvenv-mode 1))

;; If you use direnv (recommended), Emacs will pick up env vars (incl venv)
(use-package direnv
  :ensure t
  :config
  (direnv-mode))

(use-package python
  :ensure nil
  :hook (python-mode . (lambda ()
                         (setq-local tab-width 4)
                         (setq-local python-indent-offset 4))))

;; Optional: docstring helpers, etc.
(use-package python-docstring
  :ensure t
  :hook (python-mode . python-docstring-mode))

;; --- Debugging: dap-mode (optional but powerful) ---------------
;; Works with lsp-mode and provides debugger UI.
(use-package dap-mode
  :ensure t
  :after lsp-mode
  :config
  (dap-auto-configure-mode)
  (require 'dap-python))

;; --- LSP Pyright tweaks ----------------------------------------
(with-eval-after-load 'lsp-pyright
  ;; Prefer your project venv; pyright will follow VIRTUAL_ENV / direnv
  (setq lsp-pyright-auto-import-completions t)
  (setq lsp-pyright-use-library-code-for-types t))


(defhydra hydra-symbol-overlay (:hint nil)
  "
^Symbol Overlay^
----------------------------------------
  _n_: next    _p_: prev    _q_: quit
  _h_: highlight  _d_: remove  _c_: clear all
"
  ("n" symbol-overlay-jump-next)
  ("p" symbol-overlay-jump-prev)
  ("h" symbol-overlay-put)
  ("d" symbol-overlay-remove)
  ("c" symbol-overlay-remove-all)
  ("q" nil :color red))

;; --- Nice highlighting stuff
(use-package symbol-overlay
  :ensure t
  :hook ((prog-mode . symbol-overlay-mode)
         (text-mode . symbol-overlay-mode))
  :bind (:map symbol-overlay-mode-map
              ;; highlight at point (sticky)
              ("C-c o h" . symbol-overlay-put)
              ;; remove highlight at point
              ("C-c o d" . symbol-overlay-remove)
              ;; remove all highlights
              ("C-c o c" . symbol-overlay-remove-all)
              ;; navigate between matches
              ("C-c o n" . symbol-overlay-jump-next)
              ("C-c o p" . symbol-overlay-jump-prev)
	      ("C-c o o" . hydra-symbol-overlay/body))
  :config
  ;; optional: nicer behavior
  (setq symbol-overlay-idle-time 0.3))


;; ------------------------------------------------------------------
;; Ace window for faster window jumping

(use-package ace-window
  :ensure t
  :bind ("M-o" . ace-window)
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  (aw-scope 'frame)
  (aw-dispatch-always nil))


;; ------------------------------------------------------------------
;; Deadgrep - better ripgrep frontend

(use-package deadgrep
  :ensure t
  :bind ("C-c s d" . deadgrep))


;; ------------------------------------------------------------------
;; Multiple cursors

(use-package multiple-cursors
  :ensure t
  :bind (("C->"           . mc/mark-next-like-this)
         ("C-<"           . mc/mark-previous-like-this)
         ("C-c C-<"       . mc/mark-all-like-this)
         ("C-S-c C-S-c"   . mc/edit-lines)))


;; ------------------------------------------------------------------
;; Dimmer - dim inactive windows

;; (use-package dimmer
;;   :ensure t
;;   :custom
;;   (dimmer-fraction 0.3)
;;   (dimmer-adjustment-mode :foreground)
;;   (dimmer-use-colorspace :rgb)
;;   :config
;;   ;; Don't dim these buffers
;;   (dimmer-configure-which-key)
;;   (dimmer-configure-magit)
;;   (dimmer-configure-posframe)
;;   (dimmer-mode 1))

;; ------------------------------------------------------------------
;; Vterm - proper terminal inside Emacs

(use-package vterm
  :ensure t
  :custom
  (vterm-max-scrollback 10000)
  (vterm-buffer-name-string "vterm %s"))

(use-package vterm-toggle
  :ensure t
  :after vterm
  :bind ("C-c v" . vterm-toggle)
  :custom
  (vterm-toggle-fullscreen-p nil)
  (vterm-toggle-scope 'project)
  :config
  (setq vterm-toggle-cd-auto-create-buffer t))


;;; -----------------------------------------
;; Undo tree
(use-package undo-tree
  :ensure t
  :config
  (global-undo-tree-mode)
  :custom
  (undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo-tree-history"))))


;;; Browse killring easy
(use-package browse-kill-ring
  :ensure t
  :bind ("M-y" . browse-kill-ring))



;;; Avy jumping
(use-package avy
  :ensure t
  :bind (("M-g c" . avy-goto-char-2)
         ("M-g l" . avy-goto-line)))


;;; Show TODO in magit status
(use-package magit-todos
  :ensure t
  :after magit
  :config
  (magit-todos-mode 1))


;; Visit recent files
(use-package recentf
  :config
  (recentf-mode 1)
  (setq recentf-max-saved-items 500)
  (setq recentf-max-menu-items 60))


;; ---------------------------------------------------------------------------
;; JavaScript / React / JSX / TypeScript / TSX
;; ---------------------------------------------------------------------------

(use-package jtsx
  :ensure t
  :mode (("\\.jsx\\'" . jtsx-jsx-mode)
         ("\\.tsx\\'" . jtsx-tsx-mode)
         ("\\.ts\\'" . jtsx-typescript-mode)
         ("\\.js\\'" . jtsx-jsx-mode))
  :hook ((jtsx-jsx-mode . hs-minor-mode)
         (jtsx-tsx-mode . hs-minor-mode)
         (jtsx-typescript-mode . hs-minor-mode)))

;; TypeScript language server: completion, navigation, diagnostics
;; (use-package lsp-mode
;;   :ensure t
;;   :init (setq lsp-disabled-clients '(ts-ls))
;;   :commands lsp
;;   :hook ((jtsx-jsx-mode . lsp)
;;          (jtsx-tsx-mode . lsp)
;;          (jtsx-typescript-mode . lsp))
;;   :custom
;;   (lsp-completion-provider :capf)
;;   (lsp-headerline-breadcrumb-enable nil)
;;   (lsp-modeline-diagnostics-enable t)
;;   :config
;;   (setq lsp-idle-delay 0.5))

;; ESLint diagnostics for JavaScript and JSX
(use-package flycheck
  :ensure t
  :config
  (add-to-list 'flycheck-disabled-checkers 'javascript-jshint))

;; Prettier formatting
(use-package prettier
  :ensure t
  :hook ((jtsx-jsx-mode . prettier-mode)
         (jtsx-tsx-mode . prettier-mode)
         (jtsx-typescript-mode . prettier-mode)))

;; ---------------------------------------------------------------
;; Clojure completion: clojure-lsp only, dabbrev merged in

(with-eval-after-load 'lsp-mode
  ;; (advice-add #'lsp-completion-at-point :around #'cape-wrap-buster)
  )

;; (add-hook 'cider-mode-hook
;;           (lambda ()
;;             (remove-hook 'completion-at-point-functions
;;                          #'cider-complete-at-point t)))

;; (defun my/corfu-sort-dabbrev-last (cands)
;;   "Keep lsp candidates first (in their incoming order), everything else after."
;;   (let (lsp other)
;;     (dolist (c cands)
;;       (if (get-text-property 0 'lsp-completion-item c)
;;           (push c lsp)
;;         (push c other)))
;;     (nconc (nreverse lsp) (nreverse other))))

;; ;; (defun my/clojure-capf ()
;; ;;   (setq-local completion-at-point-functions
;; ;;               (list (cape-capf-super #'lsp-completion-at-point
;; ;;                                      #'cape-dabbrev)
;; ;;                     #'cape-file))
;; ;;   ;; Note: this override bypasses Corfu's sorting, so corfu-history
;; ;;   ;; ranking does not apply in Clojure buffers (it still does elsewhere).
;; ;;   (setq-local corfu-sort-override-function #'my/corfu-sort-dabbrev-last))
;; (defun my/clojure-capf ()
;;   (setq-local completion-at-point-functions
;;               (list (cape-capf-super #'lsp-completion-at-point
;;                                      #'cider-complete-at-point)
;;                     #'cape-file))
;;   (setq-local corfu-sort-override-function #'my/corfu-sort-dabbrev-last))

(defun my/corfu-sort-lsp-first (cands)
  "Put LSP candidates first and drop later ones with the same name."
  (let (lsp other)
    (dolist (c cands)
      (if (get-text-property 0 'lsp-completion-item c)
          (push c lsp)
        (push c other)))
    (cl-remove-duplicates (nconc (nreverse lsp) (nreverse other))
                          :test #'string= :from-end t)))

(defun my/lsp-capf ()
  "LSP completion, only when it is active in this buffer."
  (when (bound-and-true-p lsp-completion-mode)
    (lsp-completion-at-point)))

(defun my/clojure-capf ()
  (setq-local completion-at-point-functions
              (list (cape-capf-super #'my/lsp-capf
                                     #'cider-complete-at-point)
                    #'cape-file))
  (setq-local corfu-sort-override-function #'my/corfu-sort-lsp-first))

(add-hook 'cider-mode-hook #'my/clojure-capf)

;; [REMOVED] old hook, now handled inside my/lsp-mode-setup-completion below:
;; (add-hook 'lsp-completion-mode-hook
;;           (lambda ()
;;             (when (derived-mode-p 'clojure-mode)
;;               (my/clojure-capf))))


(defun my/orderless-flex-first (_pattern index _total)
  (and (eq index 0) 'orderless-flex))


(defun my/lsp-mode-setup-completion ()
  (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
        '(orderless))
  (add-hook 'orderless-style-dispatchers #'my/orderless-flex-first nil 'local)
  (when (derived-mode-p 'clojure-mode)   ; covers clojurescript/clojurec too
    (my/clojure-capf)))

(add-hook 'lsp-completion-mode-hook #'my/lsp-mode-setup-completion)

(add-hook 'org-mode-hook
          (lambda () (setq-local corfu-auto nil)))

(use-package org-roam
  :ensure t
  :custom
  (org-roam-directory (file-truename "~/RoamNotes"))
  (org-roam-completion-everywhere t)
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n c" . org-roam-capture)
	 :map org-mode-map
	 ("C-M-i" . completion-at-point)
	 :map org-roam-dailies-map
	 ("Y" . org-roam-dailies-capture-yesterday)
	 ("T" . org-roam-dailies-capture-tomorrow))
  :bind-keymap
  ("C-c n d" . org-roam-dailies-map)
  :config
  ;; Show tags in the node-find list
  (setq org-roam-node-display-template
        (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (require 'org-roam-dailies)
  (org-roam-db-autosync-mode))

;; ------------------------------------------------------------------
;; hl-todo - make TODO / FIXME / NOTE / CAUTION / HACK etc. stand out

(use-package hl-todo
  :ensure t
  :hook ((prog-mode . hl-todo-mode)
         (conf-mode . hl-todo-mode)
         (yaml-mode . hl-todo-mode))
  :bind (:map hl-todo-mode-map
              ("M-g t"   . hl-todo-next)
              ("M-g T"   . hl-todo-previous)
              ("C-c s t" . hl-todo-occur))
  :custom
  (hl-todo-highlight-punctuation ":")
  (hl-todo-keyword-faces
   `(("TODO"    . (:inherit hl-todo :foreground "#1e1e2e" :background "#f9e2af" :weight bold))
     ("FIXME"   . (:inherit hl-todo :foreground "#1e1e2e" :background "#f38ba8" :weight bold))
     ("BUG"     . (:inherit hl-todo :foreground "#1e1e2e" :background "#f38ba8" :weight bold))
     ("XXX"     . (:inherit hl-todo :foreground "#1e1e2e" :background "#f38ba8" :weight bold))
     ("CAUTION" . (:inherit hl-todo :foreground "#1e1e2e" :background "#fab387" :weight bold))
     ("WARNING" . (:inherit hl-todo :foreground "#1e1e2e" :background "#fab387" :weight bold))
     ("HACK"    . (:inherit hl-todo :foreground "#1e1e2e" :background "#cba6f7" :weight bold))
     ("KLUDGE"  . (:inherit hl-todo :foreground "#1e1e2e" :background "#cba6f7" :weight bold))
     ("TEMP"    . (:inherit hl-todo :foreground "#1e1e2e" :background "#cba6f7" :weight bold))
     ("NOTE"    . (:inherit hl-todo :foreground "#1e1e2e" :background "#89b4fa" :weight bold))
     ("INFO"    . (:inherit hl-todo :foreground "#1e1e2e" :background "#89b4fa" :weight bold))
     ("REVIEW"  . (:inherit hl-todo :foreground "#1e1e2e" :background "#94e2d5" :weight bold))
     ("DONE"    . (:inherit hl-todo :foreground "#1e1e2e" :background "#a6e3a1" :weight bold)))))

;; ==============================================================
;; OCaml setup
;; Needs these in your opam switch first:
;;   opam install ocaml-lsp-server ocamlformat utop
 
;; Major mode for .ml / .mli / .mly / .mll (auto-mode entries come from tuareg itself)
(use-package tuareg
  :ensure t
  :hook ((tuareg-mode . lsp)                       ; ocamllsp via lsp-mode
         (tuareg-mode . my/ocaml-format-on-save)))
 
;; Format with ocamlformat through the LSP server.
;; Only works when the project has a .ocamlformat file; errors are ignored so a
;; missing file never blocks saving.
(defun my/ocaml-lsp-format ()
  (when (bound-and-true-p lsp-mode)
    (ignore-errors (lsp-format-buffer))))
 
(defun my/ocaml-format-on-save ()
  (add-hook 'before-save-hook #'my/ocaml-lsp-format nil t))
 
;; dune / dune-project / dune-workspace files
(use-package dune
  :ensure t)
 
;; REPL: C-c C-s starts utop, C-x C-e / C-c C-b / C-c C-r send phrase/buffer/region
(use-package utop
  :ensure t
  :hook (tuareg-mode . utop-minor-mode)
  :config
  ;; Inside a dune project, this loads your project's libraries instead:
  ;; (setq utop-command "opam exec -- dune utop . -- -emacs")
  (setq utop-command "opam exec -- utop -emacs"))

(provide 'init)
;;; init.el ends here
