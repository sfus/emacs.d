;;; expand-region
;; -> https://github.com/magnars/expand-region.el/blob/master/README.md
;; -> http://d.hatena.ne.jp/syohex/20120117/1326814127
(use-package expand-region
  :ensure t
  :bind (("C-M-<SPC>" . er/expand-region)       ;; default: mark-sexp
         ("C-M-S-<SPC>" . er/contract-region)
         ;; (bind S-F11, S-F12 under terminal env.)
         ("S-<f11>" . er/expand-region)
         ("S-<f12>" . er/contract-region))
  ) ;; expand-region


;;; multiple-cursors
;; -> https://github.com/magnars/multiple-cursors.el/blob/master/README.md
(use-package multiple-cursors
  :ensure t
  :bind (("C-M-." . mc/mark-next-like-this) ;; find-tag-regexp
         ("C-M-," . mc/unmark-next-like-this)
         ("C-M->" . mc/skip-to-next-like-this)
         ("C-M-<" . mc/mark-all-like-this)
         ;; (bind S-F7, S-F8, S-F9, S-F10 under terminal env.)
         ("S-<f7>" . mc/mark-next-like-this)
         ("S-<f8>" . mc/unmark-next-like-this)
         ("S-<f9>" . mc/skip-to-next-like-this)
         ("S-<f10>" . mc/mark-all-like-this))
  ) ;; multiple-cursors


;;; helm
;; -> https://qiita.com/jabberwocky0139/items/86df1d3108e147c69e2c
(use-package helm
  :ensure t
  :bind (("M-x"     . helm-M-x)
         ("M-y"     . helm-show-kill-ring)
         ("C-M-z"   . helm-resume)
         ("C-x b"   . helm-buffers-list)
         ("C-x C-f" . helm-find-files)
         ("C-x C-r" . helm-recentf)
         ("C-x C-l" . helm-mini) ;; default: downcase-region
         ;;("C-c C-l" . helm-mini)
         ("C-c C-i" . helm-imenu) ;; default: ident-rigidly
         ("C-c o"   . helm-occur)
         ("C-c <SPC>" . helm-all-mark-rings)
         ("M-g ."   . helm-do-grep-ag)
         ("M-g /"   . my/helm-do-grep-ag-project-dir)

         :map helm-map
         ("C-p"   . helm-previous-line)
         ("C-n"   . helm-next-line)
         ("C-M-n" . helm-next-source)
         ("C-M-p" . helm-previous-source)
         ("C-h"   . delete-backward-char)
         ("<tab>" . helm-execute-persistent-action)
         ("C-i"   . helm-execute-persistent-action)
         ("M-C-i" . helm-select-action))

  :init
  (setq helm-input-idle-delay 0)
  (setq helm-exit-idle-delay 0)
  (setq helm-candidate-number-limit 500)
  (setq helm-find-files-doc-header "")
  (setq helm-command-prefix-key "C-c h")
  (setq helm-mini-default-sources '(helm-source-recentf
                                    helm-source-bookmarks
                                    helm-source-buffers-list
                                    helm-source-buffer-not-found))

  :config
  (when (executable-find "curl")
    (setq url-retrieve-synchronously t))

  ;;; helm-grep with ripgrep
  ;; -> https://www.ncaq.net/2022/02/17/21/02/27/
  (setq helm-grep-ag-command "rg --color=always --smart-case --no-heading --line-number --type-not=svg --sort=path %s -- %s %s")
  (setq helm-grep-file-path-style 'absolute)
  (defun my/helm-do-grep-ag-project-dir (arg)
    "Runs helm-do-grep-ag on files under the project directory."
    (interactive "P")
    (helm-grep-ag (expand-file-name (project-root (project-current))) arg))
  ;; helm-grep


  ;;; helm-files
  (use-package helm-files
    :bind (:map helm-find-files-map
                ("C-M-u" . helm-find-files-down-one-level)
                ("C-c C-o" . helm-ff-run-switch-other-window)
                ("C-h" . delete-backward-char))
    :config
    (remove-hook 'post-self-insert-hook 'helm-find-files--reset-level-tree)
    ) ;; helm-files

  ;;; helm for help
  (use-package help
    :bind (:map help-map
                ("a" . helm-apropos)            ;; default: apropos-command
                ("C-m" . helm-man-woman))       ;; default: view-order-manuals
    ) ;; help for helm

  (use-package org
    :bind (:map org-mode-map
                ("C-c h" . helm-org-in-buffer-headings))
    ) ;; org for helm

  ;; unset M-O to enable cursor keys on console
  (global-unset-key (kbd "M-O"))

  ) ;; helm


;;; helm-config
(use-package helm-config
  :after helm
  :bind-keymap ("C-c h" . helm-command-prefix)
  :bind (:map helm-command-map
              ("o" . helm-occur)
              ("<SPC>" . helm-all-mark-rings))
  ) ;; helm-config


;;; Desable for which-key conflicts
;; ;;; helm-descbinds
;; (use-package helm-descbinds
;;   :ensure t
;;   :after help
;;   :init
;;   (helm-descbinds-mode +1)
;;   ) ;; helm-descbinds


;; ;;; helm-ag
;; (use-package helm-ag
;;   :ensure t
;;   :bind (("M-g ." . helm-do-ag)
;;          ("M-g ," . helm-ag-pop-stack)
;;          ("M-g /" . helm-ag-project-root))
;;   :init
;;   (setq helm-ag-insert-at-point 'symbol)
;;
;;   ) ;; helm-ag


;; ;;; emacs-powerline
;; ;; -> https://github.com/jonathanchu/emacs-powerline
;; ;; -> http://blechmusik.hatenablog.jp/entry/2013/12/13/020823
;; ;; -> http://hico-horiuchi.hateblo.jp/entry/20130510/1368201907
;; (use-package powerline
;;   :ensure t
;;   :init
;;   (powerline-default-theme)
;;   :config
;;   (set-face-attribute 'mode-line nil
;;                       :background "dark slate blue"))
;;   ) ;; emacs-powerline


;;; tabbar
(use-package tabbar
  :ensure t
  :config
  ;; enable tabbar
  (call-interactively 'tabbar-mode t)

  ;; hide button
  (when (not window-system)
    (dolist (btn '(tabbar-buffer-home-button
                   tabbar-scroll-left-button
                   tabbar-scroll-right-button))
      (set btn (cons (cons "" nil) (cons "" nil)))))

  ;; disable mouse wheel to change tab (0：enable，-1: disable)
  (call-interactively 'tabbar-mwheel-mode -1)
  (remove-hook 'tabbar-mode-hook      'tabbar-mwheel-follow)
  (remove-hook 'mouse-wheel-mode-hook 'tabbar-mwheel-follow)

  ;; not use tab group (t: enable，nil: disable）
  (setq tabbar-buffer-groups-function nil)

  (with-eval-after-load "elscreen-buffer-group"
    ;; (setq tabbar-buffer-groups-function 'buffer-list)
    ;; (setq elscreen-buffer-group-exclusive t)
    )

  ;; tab separator width
  (setq tabbar-separator '(0.2))

  ;; tab changer
  (global-set-key (kbd "<C-tab>") 'tabbar-forward-tab)
  ;;(global-set-key (kbd "C-q")     'tabbar-backward-tab)

  ;; show `|' if console emacs
  (if (not window-system)
      (setq tabbar-separator-value "|"))

  ;; color (see also custom theme-setting.el)
  (setq tabbar-background-color "gray50")

  ;; hide `*...*' buffers
  ;; -> http://ser1zw.hatenablog.com/entry/2012/12/31/022359

  (defvar my/tabbar-invisible-buffers '("TAGS" "GTAGS" "GRTAGS" "GPATH"))
  (defvar my/tabbar-invisible-buffers-regexp '("^magit\\(-.*\\)?:"
                                               "^CAPTURE\\(-\\d\\)?-\\*notes\\*"
                                               "\\(business\\|private\\|inbox\\|routine\\)\\.org"
                                               "_\\(LOCAL\\|REMOTE\\|BASE\\)_\\d\\{5\\}"))
  (defvar my/tabbar-visible-*-buffers '("*scratch*" "*Messages*" "*notes*" "*Help*"))
  (defun my/tabbar-buffer-list ()
    (interactive)
    (delq nil
          (mapcar #'(lambda (buf)
                      (cond
                       ((seq-find (lambda (name) (string-match (format "^%s\\(<.*>\\)?$" name) (buffer-name buf))) my/tabbar-invisible-buffers) nil)
                       ((seq-find (lambda (regexp) (string-match regexp (buffer-name buf))) my/tabbar-invisible-buffers-regexp) nil)
                       ((member (buffer-name buf) my/tabbar-visible-*-buffers) buf)
                       ((eq (current-buffer) buf) buf)
                       ((char-equal ?* (aref (buffer-name buf) 0)) nil)
                       ((char-equal ?\  (aref (buffer-name buf) 0)) nil)
                       ((buffer-file-name buf) buf)
                       ((buffer-live-p buf) buf)))
                  (buffer-list))))
  (setq tabbar-buffer-list-function 'my/tabbar-buffer-list)

  ;; enable tabbar on persp-mode
  (with-eval-after-load "persp-mode"
    (setq persp-buffer-list-function 'my/tabbar-buffer-list))

  ) ;; tabbar


;;; elscreen
(use-package elscreen
  :ensure t
  :bind (("C-M-t" . elscreen-editutil-clone-only-this-window) ;; default: transpose-sexps
         ("M-z" . elscreen-next) ;; default: zap-to-char
         ("M-t" . elscreen-toggle) ;; default: transpose-words
         ("M-Z" . elscreen-previous))
  :init
  (setq elscreen-prefix-key (kbd "C-z C-z"))
  ;; (setq elscreen-display-screen-number nil)
  (setq elscreen-display-tab nil)
  (setq elscreen-tab-display-kill-screen nil)
  (setq elscreen-mode-to-nickname-alist
        '(("^dired-mode$" . (lambda () (format "Dired(%s/)" (buffer-name))))
          ("^Info-mode$" . (lambda ()
                             (format "Info(%s)" (file-name-nondirectory Info-current-file))))))
  (setq elscreen-buffer-to-nickname-alist
        '(("Minibuf". "")))

  (with-eval-after-load "projectile"
    ;; Change elscreen-prefix "C-z" to "C-z C-z"
    (require 'elscreen)
    (define-key projectile-command-map (kbd "C-z") elscreen-map))

  :config
  (elscreen-start)

  (with-eval-after-load "projectile"
    ;; Change elscreen-prefix "C-z" to "C-z C-z"
    ;;(define-key projectile-command-map (kbd "C-z") elscreen-map)
    (define-key elscreen-map (kbd "C-z") 'elscreen-toggle)
    (define-key elscreen-map (kbd ",") 'elscreen-screen-nickname)
    (define-key elscreen-map (kbd "C") 'elscreen-clone))

  ;; elscreen-editutil-clone-only-this-window
  ;; -> https://github.com/syohex/emacs-editutil/blob/master/elscreen-editutil.el
  (defun elscreen-editutil-clone-only-this-window ()
    (interactive)
    (call-interactively 'elscreen-clone)
    (delete-other-windows))

  ) ;; elscreen


;;; popper
;; -> https://github.com/karthink/popper
(use-package popper
  :ensure t
  :bind (("C-c p" . popper-toggle)
         ("C-c P" . popper-cycle))
  :init
  (defconst my/popup-side-window-functions
    '(display-buffer-reuse-window display-buffer-in-side-window))

  ;; Each rule is (CONDITION . ACTION).  CONDITION is a buffer-name
  ;; regexp or a major mode, which both popper and `display-buffer-alist'
  ;; accept.  ACTION, a `display-buffer' action, replaces the default
  ;; bottom side window of 15 lines.
  (defconst my/popup-buffer-rules
    `(;; Emacs
      ("\\`\\*Miniedit Help\\*\\'")
      ("\\`\\*Help\\*\\'")
      (help-mode)
      (completion-list-mode)
      (compilation-mode)
      (grep-mode)
      (occur-mode)
      ("\\`\\*Pp Macroexpand Output\\*\\'")
      ("\\`\\*Shell Command Output\\*\\'")
      ("\\`\\*sdic\\*\\'")
      ;; Undo-Tree
      ("\\` \\*undo-tree\\*\\'"
       ,my/popup-side-window-functions (side . right) (window-width . 60))
      ;; Anything
      ("^\\*anything.*\\*$")
      ;; Ruby
      ("\\`\\*ri-doc\\*\\'"
       ,my/popup-side-window-functions (side . bottom) (window-height . 20))
      (inf-ruby-mode
       ,my/popup-side-window-functions (side . bottom) (window-height . 20))
      ;; Python
      ("\\`\\*Python\\*\\'")
      ("\\`\\*Python Help\\*\\'"
       ,my/popup-side-window-functions (side . bottom) (window-height . 20))
      ("\\`\\*jedi:doc\\*\\'")
      ;; Go: split the main window, as a left side window would take
      ;; over treemacs' one.
      ("\\`\\*go-direx:"
       (display-buffer-reuse-window display-buffer-in-direction)
       (direction . left) (window . main) (window-width . 0.3) (dedicated . t))
      ;; flycheck
      (flycheck-error-list-mode)
      ;; CoffeeScript
      ("\\`\\*CoffeeREPL\\*\\'")
      ;; Clojure
      (cider-repl-mode)
      ;; Scheme
      ("\\`\\*scheme\\*\\'")
      ;; Slime
      ("\\`\\*slime-apropos\\*\\'")
      ("\\`\\*slime-macroexpansion\\*\\'")
      ("\\`\\*slime-description\\*\\'")
      ("\\`\\*slime-compilation\\*\\'")
      ("\\`\\*slime-xref\\*\\'")
      (sldb-mode)
      (slime-repl-mode)
      (slime-connection-list-mode))
    "Buffers shown as popups, with where to show them.")

  (dolist (rule my/popup-buffer-rules)
    (let ((condition (car rule)))
      (add-to-list 'display-buffer-alist
                   `(,(if (symbolp condition)
                          (cons 'major-mode condition)
                        condition)
                     ,@(or (cdr rule)
                           `(,my/popup-side-window-functions
                             (side . bottom) (window-height . 15))))
                   t)))
  (setq popper-reference-buffers (mapcar #'car my/popup-buffer-rules))
  ;; Leave placement to `display-buffer-alist'.
  (setq popper-display-control nil)
  (popper-mode 1)

  ;; Close the latest popup on C-g, as popwin did.
  (defun my/popper-close-on-quit (&rest _)
    (when (and (bound-and-true-p popper-mode)
               popper-open-popup-alist)
      (popper-close-latest)))
  (advice-add 'keyboard-quit :before #'my/popper-close-on-quit)
  ) ;; popper


;;; Replaced by popper and display-buffer-alist
;; ;;; popwin
;; (use-package popwin
;;   :ensure t
;;   ;;:bind-keymap ("M-g w" . popwin:keymap)
;;   ;;:bind ("M-g w i" . import-popwin)
;;   ;; ;; helm binding
;;   ;; ;; (global-set-key (kbd "C-h l")  'popwin:popup-last-buffer)
;;   ;; ;; (global-set-key (kbd "C-h SPC") 'popwin:select-popup-window)
;;
;;   :config
;;   (popwin-mode 1)
;;
;;   ;; remove from default config
;;   (dolist (stuff '("*vc-diff*" "*vc-change-log*"))
;;     (delete stuff popwin:special-display-config))
;;
;;   ;; basic
;;   (push '("*Help*" :stick t :noselect t) popwin:special-display-config)
;;   (push '("*sdic*") popwin:special-display-config)
;;
;;   ;; Ruby
;;   (push '("*ri-doc*" :stick t :height 20) popwin:special-display-config)
;;   (push '(inf-ruby-mode :stick t :height 20) popwin:special-display-config)
;;
;;   ;; python
;;   (push '("*Python*"   :stick t) popwin:special-display-config)
;;   (push '("*Python Help*" :stick t :height 20) popwin:special-display-config)
;;   (push '("*jedi:doc*" :stick t :noselect t) popwin:special-display-config)
;;
;;   ;; Go
;;   (push '("^\*go-direx:" :position left :width 0.3 :dedicated t :stick t :regexp t)
;;         popwin:special-display-config)
;;
;;   ;; flycheck
;;   (push '(flycheck-error-list-mode :stick t) popwin:special-display-config)
;;
;;   ;; CoffeeScript
;;   (push '("*CoffeeREPL*" :stick t) popwin:special-display-config)
;;
;;   ;; Clojure
;;   (push '(cider-repl-mode :stick t) popwin:special-display-config)
;;
;;   ;; Slime
;;   ;;   Apropos
;;   (push '("*slime-apropos*") popwin:special-display-config)
;;   ;;   Macroexpand
;;   (push '("*slime-macroexpansion*") popwin:special-display-config)
;;   ;;   Help
;;   (push '("*slime-description*") popwin:special-display-config)
;;   ;;   Compilation
;;   (push '("*slime-compilation*" :noselect t) popwin:special-display-config)
;;   ;;   Cross-reference
;;   (push '("*slime-xref*") popwin:special-display-config)
;;   ;;   Debugger
;;   (push '(sldb-mode :stick t) popwin:special-display-config)
;;   ;;   REPL
;;   (push '(slime-repl-mode) popwin:special-display-config)
;;   ;;   Connections
;;   (push '(slime-connection-list-mode) popwin:special-display-config)
;;
;;   ;; Direx
;;   (push '(direx:direx-mode :position left :width 40 :dedicated t) popwin:special-display-config)
;;
;;   ;; popwin calls `delete-other-windows' on the selected window when it
;;   ;; makes a popup, which fails on a side window such as treemacs'.
;;   ;; Build the popup from the frame's main window instead.
;;   (defun my/popwin--avoid-side-window (window)
;;     (if (window-parameter window 'window-side)
;;         (window-main-window (window-frame window))
;;       window))
;;   (advice-add 'popwin:last-selected-window :filter-return
;;               #'my/popwin--avoid-side-window)
;;
;;   ) ;; popwin


;;; Replaced by treemacs
;; ;;;; direx
;; ;; -> https://github.com/m2ym/direx-el
;; (use-package direx
;;   :ensure t
;;   :bind (("C-c j" . my/dired-jump)
;;          :map direx:direx-mode-map
;;          ("C-h" . direx:up-item)
;;          ("C-g" . quit-window))
;;
;;   :init
;;   ;; http://syohex.hatenablog.com/entry/20130202/1359814263
;;   (defun my/dired-jump ()
;;     (interactive)
;;     (cond (current-prefix-arg
;;            (dired-jump))
;;           ((not (one-window-p)
;;                 ;; (< (window-width) 100)
;;                 )
;;            (or (ignore-errors
;;                  (direx-project:jump-to-project-root) t)
;;                (direx:jump-to-directory)))
;;           (t
;;            (or (ignore-errors
;;                  (direx-project:jump-to-project-root-other-window) t)
;;                (direx:jump-to-directory-other-window)))))
;;
;;   :config
;;   ;; direx:item leaves children/overlay/open without :initform and reads
;;   ;; them before they are set; current EIEIO signals unbound-slot there.
;;   ;; Read unbound slots as nil, as older EIEIO did.
;;   (cl-defmethod slot-unbound ((_obj direx:item) _class _slot _fn) nil)
;;
;;   ;; Disable helm-mode on direx:do-copy-files
;;   (defun my/direx--copy-files-around (orig-fun &rest args)
;;     (let ((helm-mode-p helm-mode))
;;       (when helm-mode-p (helm-mode -1))
;;       (unwind-protect
;;           (apply orig-fun args)
;;         (when helm-mode-p (helm-mode 1)))))
;;   (advice-add 'direx:do-copy-files :around #'my/direx--copy-files-around)
;;   ) ;; direx


;;;; treemacs
;; -> https://github.com/Alexander-Miller/treemacs
(use-package treemacs
  :ensure t
  :bind (("C-x C-j" . my/treemacs-jump))
  :init
  ;; treemacs shares one list of workspaces across frames but lets each
  ;; frame pick its own workspace.  Give every project a workspace named
  ;; after its root, so frames showing different projects do not rewrite
  ;; each other's tree.
  (defun my/treemacs-show-project-workspace ()
    ;; The workspace functions are not autoloaded.
    (require 'treemacs)
    (let* (;; Must come first: it loads the persisted workspaces, which the
           ;; lookup and creation below neither load nor survive.
           (current (treemacs-current-workspace))
           ;; treemacs stores project paths as truenames; name the
           ;; workspace the same way so a symlinked path finds it too.
           (root (file-truename
                  (or (when-let ((project (project-current)))
                        (project-root project))
                      default-directory)))
           (path (directory-file-name root))
           (workspace (or (treemacs-find-workspace-by-name path)
                          (cadr (treemacs-do-create-workspace path)))))
      (unless (eq workspace current)
        (treemacs-do-switch-workspace workspace))
      (unless (treemacs-workspace->projects workspace)
        (treemacs-do-add-project-to-workspace
         path (file-name-nondirectory path)))
      (treemacs-select-window)))

  (defun my/treemacs-jump ()
    "Show the current project's own treemacs workspace; with a prefix, `dired-jump'."
    (interactive)
    (if current-prefix-arg
        (dired-jump)
      (my/treemacs-show-project-workspace)))

  ;; Open a directory as a tree when emacsclient or emacs is given a
  ;; directory: server-switch-hook runs after a client's buffer is shown,
  ;; emacs-startup-hook after the command-line arguments are visited.
  (defun my/treemacs-show-tree-for-directory ()
    (with-current-buffer (window-buffer (selected-window))
      (when (and (derived-mode-p 'dired-mode)
                 (one-window-p))
        (my/treemacs-jump))))
  (add-hook 'server-switch-hook #'my/treemacs-show-tree-for-directory)
  (add-hook 'emacs-startup-hook #'my/treemacs-show-tree-for-directory)

  (defvar my/treemacs-changed-only-roots nil
    "Project roots (truenames, no trailing slash) whose trees show only
files with git changes.")

  ;; The git status table maps paths to faces, not to the status
  ;; characters the docstring of `treemacs-pre-file-insert-predicates'
  ;; describes.
  (defconst my/treemacs-changed-faces
    '(treemacs-git-modified-face
      treemacs-git-untracked-face
      treemacs-git-added-face
      treemacs-git-renamed-face
      treemacs-git-conflict-face)
    "Git status faces of the files a changed-only tree keeps.")

  (defun my/treemacs--normalize-root (path)
    (directory-file-name (file-truename (expand-file-name path))))

  (defun my/treemacs-hide-unchanged-p (path git-info)
    "Return non-nil when PATH is in a changed-only project and neither has
a git change nor contains one."
    (and (seq-some (lambda (root)
                     (or (string= path root)
                         (string-prefix-p (file-name-as-directory root) path)))
                   my/treemacs-changed-only-roots)
         (not (memq (gethash path git-info) my/treemacs-changed-faces))
         (not (and (file-directory-p path)
                   (let ((prefix (file-name-as-directory path)))
                     (catch 'found
                       (maphash (lambda (file face)
                                  (when (and (string-prefix-p prefix file)
                                             (memq face my/treemacs-changed-faces))
                                    (throw 'found t)))
                                git-info)
                       nil))))))

  (defun my/treemacs--refresh-project (root)
    "Redraw every treemacs buffer showing ROOT, if treemacs is loaded."
    (when (featurep 'treemacs)
      ;; Recentering fails for a buffer not shown in the selected window,
      ;; which is the case for every other frame's tree.
      (treemacs-without-recenter
       (treemacs-run-in-every-buffer
        (when (equal (treemacs-workspace->name workspace) root)
          (treemacs--do-refresh (current-buffer) 'all))))))

  (defun my/treemacs-changed-only-on (path)
    "Show only files with git changes in the trees of the project at PATH."
    (let ((root (my/treemacs--normalize-root path)))
      (add-to-list 'my/treemacs-changed-only-roots root)
      (my/treemacs--refresh-project root)))

  (defun my/treemacs-changed-only-off (path)
    "Show all files again in the trees of the project at PATH."
    (let ((root (my/treemacs--normalize-root path)))
      (setq my/treemacs-changed-only-roots
            (delete root my/treemacs-changed-only-roots))
      (my/treemacs--refresh-project root)))

  (defun my/treemacs-toggle-changed-only ()
    "Toggle showing only files with git changes for this tree's project."
    (interactive)
    (let ((root (treemacs-workspace->name (treemacs-current-workspace))))
      (if (member root my/treemacs-changed-only-roots)
          (my/treemacs-changed-only-off root)
        (my/treemacs-changed-only-on root))))

  :config
  (setq treemacs-width 40)
  ;; Persisted projects whose directory is gone (removed worktrees) are
  ;; dropped silently.  The default 'ask prompts from completing-read,
  ;; which blocks the daemon when treemacs first loads from
  ;; server-switch-hook.
  (setq treemacs-missing-project-action 'remove)
  ;; The changed-only filter reads the git status table at render time;
  ;; deferred mode hands it only the previous run's results.
  (treemacs-git-mode 'extended)
  (add-to-list 'treemacs-pre-file-insert-predicates #'my/treemacs-hide-unchanged-p)
  (define-key treemacs-toggle-map (kbd "m") #'my/treemacs-toggle-changed-only)
  (define-key treemacs-mode-map (kbd "j") #'treemacs-next-line)
  (define-key treemacs-mode-map (kbd "k") #'treemacs-previous-line)
  (define-key treemacs-mode-map (kbd "C-h") #'treemacs-COLLAPSE-action)
  (define-key treemacs-mode-map (kbd ",") #'my/treemacs-toggle-changed-only)
  ) ;; treemacs


;;; anzu
(use-package anzu
  :ensure t
  :bind (("M-%" . anzu-query-replace)
         ("ESC M-%" . anzu-query-replace-at-cursor)
         ("C-x %" . anzu-replace-at-cursor-thing)
         ("M-'" . avy-goto-word-1) ;; default: abbrev-prefix-mark
         :map isearch-mode-map
              ([remap isearch-query-replace] . anzu-isearch-query-replace)
              ([remap isearch-query-replace-regexp] . anzu-isearch-query-replace-regexp))
  :init
  (setq anzu-mode-lighter "")
  (setq anzu-deactivate-region t)
  (setq anzu-search-threshold 1000)
  (setq anzu-replace-threshold 50)
  (setq anzu-replace-to-string-separator " => ")
  :config
  (global-anzu-mode +1)
  ) ;; anzu


;;; avy
(use-package avy
  :ensure t
  :bind (:map isearch-mode-map
              ("M-a" . avy-isearch))
  :init
  (setq avy-case-fold-search nil)
  ) ;; avy


;;; buffer-move
(use-package buffer-move
  :ensure t
  :bind (("M-g h" . buf-move-left)
         ("M-g j" . buf-move-down)
         ("M-g k" . buf-move-up)
         ("M-g l" . buf-move-right))
  ) ;; buffer-move


;;; smooth-scroll
;; -> https://github.com/k-talo/smooth-scroll.el
;; -> https://www.emacswiki.org/emacs/SmoothScrolling
;; -> https://qiita.com/ShingoFukuyama/items/429199542c38625c5554
(use-package smooth-scroll
  :defer t
  :init
  (setq smooth-scroll/vscroll-step-size 4) ;; default: 2
  :config
  (smooth-scroll-mode t)
  ) ;; smooth-scroll


;; ;;; yascroll
;; (use-package yascroll
;;   :config
;;   (global-yascroll-bar-mode 1)
;;   ;; (custom-set-variables
;;   ;;  '(yascroll:delay-to-hide nil))
;;   ) ;; yascroll


;;; which-key
;; disable helm-descbinds for which-key conflicts
(use-package helm-descbinds
  :ensure t
  :disabled t)
(use-package which-key
  :ensure t
  :init
  (setq which-key-lighter "")
  (setq which-key-idle-delay 0.5)
  (which-key-mode +1)
  ) ;; which-key


;;; smartrep
(use-package smartrep
  :defer t
  :ensure t
  :config
  (setq smartrep-mode-line-active-bg nil)
  (setq smartrep-mode-line-string-activated "<<< SmartRep >>>")
  ) ;; smartrep


;;; undo-tree
(use-package undo-tree
  :ensure t
  :bind (("C-S-/" . undo-tree-redo) ;; C-S-/ => redo
         ("C-M-_" . undo-tree-redo) ;; C-M-_ => redo (Esc C-/ on console)
         :map undo-tree-map
         ("C-/" . undo-tree-undo)
         ("M-_" . nil))
  :init
  (setq undo-tree-mode-lighter nil) ;; delete minor-mode in mode-line
  (setq undo-tree-auto-save-history nil)
  ;; Enable at startup.  In :config this would wait until one of the
  ;; bound keys is pressed, leaving early edits outside the undo tree.
  (global-undo-tree-mode)
  ) ;; undo-tree


;;; hippie-expand
;; http://emacs.rubikitch.com/sd1409-migemo-ace-jump-mode-dabbrev/
(use-package hippie-expand
  :defer t
  :init
  (setq hippie-expand-verbose nil)
  (setq hippie-expand-try-functions-list
        '(try-expand-dabbrev
          try-complete-file-name
          try-complete-file-name-partially
          try-expand-dabbrev-all-buffers))
  ) ;; hippie-expand


;;; editutil
;; My own editing utilities (helm-editutil.el is bundled in the same repo)
(use-package editutil
  :vc (:url "https://github.com/sfus/emacs-editutil" :rev :newest)
  :defer t
  ) ;; editutil


;;; text-adjust:
;; -> http://www.taiyaki.org/elisp/text-adjust/
;; -> http://d.hatena.ne.jp/rubikitch/20090220/text_adjust
;;      http://www.rubyist.net/~rubikitch/archive/mell.el
;;      http://www.rubyist.net/~rubikitch/archive/text-adjust.el
;; -> https://github.com/uwabami/text-adjust.el
(use-package text-adjust
  :vc (:url "https://github.com/sfus/text-adjust.el" :rev :newest)
  :bind ("C-x M-q" . text-adjust-space)
  :init
  ;; full-width character to ignore
  (setq text-adjust-hankaku-except "　？！＠ー〜、，。．")
  ;; concider margin on text-adjust-fill-region
  (setq adaptive-fill-regexp "[ \t]*")
  (setq adaptive-fill-mode t)
  ;; change rule for TeX
  (setq text-adjust-rule-space
        '((("\\cK\\|\\cC\\|\\cH" "" "[[(0-9a-zA-Z+$]")   " ")
          (("[])/!?0-9a-zA-Z+$]" "" "\\cK\\|\\cC\\|\\cH") " ")))
  ) ;; text-adjust

;;; gist
;; -> https://github.com/defunkt/gist.el
;; git config --global github.user <your-github-user-name>
;; git config --global github.oauth-token <your-personal-access-token-with-gist-scope>
(use-package gist
  :defer t
  :ensure t
  ) ;; gist

;; multi-files gist support (indicated by a '+' in the gist list)
;; improved gist-list buffer, based on tabulated-list.el (same codebase as package.el) New keybindings:
;; g : reload the gist list from server
;; e : edit current gist description
;; k : delete current gist
;; + : add a file to the current gist
;; - : remove a file from the current gist
;; y : print current gist url
;; b : browse current gist
;; * : star gist
;; ^ : unstar gist
;; f : fork gist
;; in-place edition. While viewing a gist file buffer, you can:
;; C-x C-s : save a new version of the gist
;; C-x C-w : rename some file
;; dired integration. From a dired buffer, you can:
;; @ : make a gist out of marked files (with a prefix, make it private)


;;; paredit
;; -> http://www.daregada.sakuraweb.com/paredit_tutorial_ja.html
(use-package paredit
  :ensure t
  :bind (:map paredit-mode-map
              ("C-c C-q" . paredit-reindent-defun)
              ("C-c C-j" . eval-print-last-sexp)
              ("M-q" .  nil)
              ("M-)" . move-past-close-and-reindent)

              ("M-P" . paredit-splice-sexp-killing-backward)
              ("M-p" . my/paredit-add-to-previous-list)
              ("M-n" . my/paredit-forward-barf-sexp)
              )
  :init
  ;; (dolist (hook '(emacs-lisp-mode-hook
  ;;                 lisp-mode-hook
  ;;                 ielm-mode-hook
  ;;                 scheme-mode-hook
  ;;                 inferior-scheme-mode-hook
  ;;                 clojure-mode-hook
  ;;                 cider-repl-mode-hook
  ;;                 sly-mrepl-mode-hook))
  ;;   (add-hook hook 'enable-paredit-mode))

  :config
  (defun my/paredit-add-to-previous-list ()
    (interactive)
    (back-to-indentation)
    (paredit-add-to-previous-list)
    (back-to-indentation))

  (defun my/paredit-forward-barf-sexp ()
    (interactive)
    (back-to-indentation)
    (paredit-forward-barf-sexp)
    (back-to-indentation))

  ) ;; paredit


;;; Evil
;; -> https://github.com/emacs-evil/evil
;; -> https://evil.readthedocs.io/en/latest/index.html
;; -> https://tarao.hatenablog.com/entry/20130303/evil_intro
(use-package evil
  :ensure t
  :init
  (setq evil-toggle-key "C-o")
  :config
  ;;(evil-mode 1)

  ;; -> https://tarao.hatenablog.com/entry/20130304/evil_config
  (defun my/evil-paste-pop-around (orig-fun &rest args)
    ;; evil-paste-popできなかったらprevious-lineする
    "If there is no just-yanked stretch of killed text, just move to previous line."
    (condition-case err
        (apply orig-fun args)
      (error (if (eq this-command 'evil-paste-pop)
                 (call-interactively 'previous-line)
               (signal (car err) (cdr err))))))
  (advice-add 'evil-paste-pop :around #'my/evil-paste-pop-around)

  (defun my/evil-paste-pop-next-around (orig-fun &rest args)
    ;; evil-paste-pop-nextできなかったらnext-lineする
    "If there is no just-yanked stretch of killed text, just move to next line."
    (condition-case err
        (apply orig-fun args)
      (error (if (eq this-command 'evil-paste-pop-next)
                 (call-interactively 'next-line)
               (signal (car err) (cdr err))))))
  (advice-add 'evil-paste-pop-next :around #'my/evil-paste-pop-next-around)

  ) ;; Evil


;; C-), C-<right>   : paredit-forward-slurp-sexp
;; C-}, C-<left>    : paredit-forward-barf-sexp
;; M-(              : paredit-wrap-round
;; M-s              : paredit-splice-sexp
;; M-<up>           : paredit-splice-sexp-killing-backward
;; M-r              : paredit-raise-sexp

;;;;;
;;  C-d         paredit-forward-delete
;;  C-j         paredit-newline
;;  C-k         paredit-kill
;;  "           paredit-doublequote
;;  (           paredit-open-round
;;  )           paredit-close-round
;;  ;           paredit-semicolon
;;  [           paredit-open-square
;;  \           paredit-backslash
;;  ]           paredit-close-square
;;  DEL         editutil-paredit-backward-delete
;;  C-(         paredit-backward-slurp-sexp
;;  C-)         paredit-forward-slurp-sexp
;;  C-{         paredit-backward-barf-sexp
;;  C-}         paredit-forward-barf-sexp
;;  <C-M-left>  paredit-backward-slurp-sexp
;;  <C-M-right> paredit-backward-barf-sexp
;;  <C-left>    paredit-forward-barf-sexp
;;  <C-right>   paredit-forward-slurp-sexp
;;  <M-down>    paredit-splice-sexp-killing-forward
;;  <M-up>      paredit-splice-sexp-killing-backward
;;  <delete>    paredit-forward-delete
;;  <deletechar>    paredit-forward-delete
;;  C-c C-q     paredit-reindent-defun
;;  C-M-b       paredit-backward
;;  C-M-d       paredit-forward-down
;;  C-M-f       paredit-forward
;;  C-M-n       paredit-forward-up
;;  C-M-p       paredit-backward-down
;;  C-M-u       paredit-backward-up
;;  M-"         paredit-meta-doublequote
;;  M-(         paredit-wrap-round
;;  M-;         paredit-comment-dwim
;;  M-?         paredit-convolute-sexp
;;  M-J         paredit-join-sexps
;;  M-S         paredit-split-sexp
;;  M-d         paredit-forward-kill-word
;;  M-r         paredit-raise-sexp
;;  M-s         paredit-splice-sexp
;;  M-DEL       paredit-backward-kill-word
;;  ESC <C-left>    paredit-backward-slurp-sexp
;;  ESC <C-right>   paredit-backward-barf-sexp
;;  ESC <down>  paredit-splice-sexp-killing-forward
;;  ESC <up>    paredit-splice-sexp-killing-backward
;;  C-c C-M-l   paredit-recenter-on-sexp
