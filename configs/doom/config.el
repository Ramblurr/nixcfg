;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

(defmacro comment (&rest body)
  "Ignore BODY, yields nil."
  nil)

;; Fonts ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq doom-font (font-spec :family "Iosevka" :size 16))
(setq doom-font (font-spec :family "RamsevkaTerm Nerd Font" :size 16))
;;(setq doom-font (font-spec :family "Berkeley Mono UltraCondensed" :size 16))
;;(setq doom-font (font-spec :family "Berkeley Mono ExtraCondensed" :size 17))
(setq doom-variable-pitch-font (font-spec :family "Iosevka Aile"))
(setq doom-serif-font (font-spec :family "Iosevka Etoile"))
(setq nerd-icons-font-names '( "RamsevkaTerm Nerd Font" "Iosevka Nerd Font Mono" "Symbols Nerd Font"))

;; get the family string from the doom-font variable containing the font-spec

(setq confirm-kill-emacs nil)

(setq doom-theme 'doom-gruvbox)
(show-paren-mode t)
(setq show-paren-style 'parenthesis)
(setq doom-gruvbox-brighter-comments t)
(setq doom-gruvbox-dark-variant 'hard)
(setq display-line-numbers-type 'relative)

(defface my-face-faded nil
  "Faded face is for information that are less important.")

(comment
  (use-package! modus-themes
    :init
    (defun my/modus-themes-custom-faces (&rest _)
      (modus-themes-with-colors
        (custom-set-faces
          ;; Make foreground the same as background for a uniform bar on
          ;; Doom Emacs.
          ;;
          ;; Doom should not be implementing such hacks because themes
          ;; cannot support them:
          ;; <https://protesilaos.com/codelog/2022-08-04-doom-git-gutter-modus-themes/>.
          `(git-gutter-fr:added ((,c :foreground ,bg-added-fringe)))
          `(git-gutter-fr:deleted ((,c :foreground ,bg-removed-fringe)))
          `(git-gutter-fr:modified ((,c :foreground ,bg-changed-fringe))))))
    (add-hook! 'modus-themes-after-load-theme-hook 'my/modus-themes-custom-faces)

    (setopt
      modus-themes-completions '((matches . (extrabold background intense))
                                  (selection . (semibold accented intense))
                                  (popup . (accented)))
      modus-themes-common-palette-overrides
      '((bg-paren-match bg-magenta-intense)
         (underline-paren-match fg-main) )
      )

    (comment
      (custom-theme-set-faces! '(modus-vivendi)
        `(symex-highlight-face     :inherit ,nil :background ,(modus-themes-get-color-value 'bg-active) :weight ,'normal)
        `(clojure-discard-face     :foreground ,(modus-themes-get-color-value 'bg-active))
        `(my-face-faded            :foreground ,(modus-themes-get-color-value 'fg-dim))))))


(custom-theme-set-faces! '(doom-gruvbox)
  `(symex-highlight-face     :background ,(doom-color 'base3) :weight ,'bold)
  `(show-paren-match         :foreground ,(doom-color 'orange) :background ,(doom-color 'base3) :weight ,'extra-bold)
  `(cursor                   :background ,(doom-color 'base8))
  `(my-face-faded            :background ,(doom-color 'bg) :foreground ,(doom-color 'grey))
  `(shadow                   :background ,(doom-color 'bg) :foreground ,(doom-color 'base4))
  `(line-number              :background ,(doom-color 'bg) :foreground ,(doom-color 'base5))
  ;; `(font-lock-comment-face   :foreground ,(doom-color 'green))
  ;; `(font-lock-constant-face  :foreground ,(doom-color 'violet))
  ;; `(font-lock-builtin-face   :foreground ,(doom-color 'orange))
  ;; `(font-lock-keyword-face   :inherit ,'default :foreground ,'unspecified :weight ,'unspecified)
  )


(defun my/clojure-faces ()
  (comment
    (setq-local +my/face-remap-cookies
      (list
        (face-remap-add-relative 'font-lock-comment-face :foreground (doom-color 'yellow))
        (face-remap-add-relative 'font-lock-doc-face :foreground (doom-color 'yellow))
        ;; (face-remap-add-relative 'font-lock-constant-face :inherit 'default)
        (face-remap-add-relative 'font-lock-function-name-face :foreground (doom-color 'teal))
        (face-remap-add-relative 'font-lock-string-face :foreground (doom-color 'blue))
        (face-remap-add-relative 'font-lock-number-face :foreground (doom-color 'blue))
        ;; (face-remap-add-relative 'lsp-face-highlight-textual :foreground (doom-color 'yellow))
        (face-remap-add-relative 'clojure-keyword-face :foreground (doom-color 'violet))
        (face-remap-add-relative 'font-lock-keyword-face :inherit 'default :foreground 'unspecified)
        ;; (face-remap-add-relative 'font-lock-keyword-face :foreground (doom-color 'teal))

        )       )))

(defun my/dim-parens ()
  "Make parenthesis less prominent by matching comment face."
  (font-lock-add-keywords nil `((,(rx (any "()")) . 'my-face-faded))))

(defun my/fade-characters ()
  "Make some characters less prominent."
  (font-lock-add-keywords nil `((,(rx (any "[]{}_&#%~@.,")) . 'my-face-faded))))


;; Aggressive auto backup feature
;; I've been bit y undo corruption too many times to fully trust emacs with my
;; code. Since we don't have an intellij style Local History feature, we just
;; keep a ton of backups around.
(defun force-backup-of-buffer ()
  (setq buffer-backed-up nil))
(add-hook 'before-save-hook  'force-backup-of-buffer)


(after! projectile
  ;; Projects all over
  (setq projectile-project-search-path '(("~/src" . 3)
                                          ("~/src/scratch" . 3)
                                          ("~/work" . 3)))

  ;; Show me projects in LIFO order
  (setq projectile-sort-order 'recently-active)
  ;;(add-to-list 'projectile-globally-ignored-directories ".ccls-cache")

  ;; Projectile walks the search path in Elisp, which takes ages over a few
  ;; thousand repos. bfs finds the same git repos in well under a second.
  (advice-add #'projectile-discover-projects-in-search-path
              :override #'my/projectile-discover-projects)

  ;; Projectile resolves the true name of every known project on each switch
  ;; to apply the ignore rules, which it already applied when adding them.
  (advice-add #'projectile-relevant-known-projects :around
              (lambda (fn)
                (let (projectile-ignored-projects projectile-ignored-project-function)
                  (funcall fn)))
              '((name . my/projectile-skip-ignore-check))))

(defun my/projectile-discover-projects ()
  "Add every git repo under `projectile-project-search-path' to the known projects."
  (interactive)
  (unless projectile-known-projects
    (projectile-load-known-projects))
  (let ((before (length projectile-known-projects))
        found)
    (pcase-dolist (`(,dir . ,depth) projectile-project-search-path)
      (dolist (git (ignore-errors
                     (process-lines "bfs" "-L" (expand-file-name dir)
                                    "-maxdepth" (number-to-string (1+ depth))
                                    "-name" ".git" "-type" "d"
                                    "-exclude" "-name" "node_modules"
                                    "-exclude" "-name" "vendor"
                                    "-exclude" "-name" "dist"
                                    "-exclude" "-name" "build"
                                    "-exclude" "-name" "target"
                                    "-exclude" "-name" ".cache"
                                    "-exclude" "-name" ".direnv")))
        (push (abbreviate-file-name (file-name-directory git)) found)))
    (setq projectile-known-projects
          (seq-uniq (append projectile-known-projects (nreverse found))))
    (projectile-merge-known-projects)
    (message "Discovered %d new projects"
             (- (length projectile-known-projects) before))))

(map! :leader "p D" #'my/projectile-discover-projects)


;; ensure identically named files are shown in the buffer switcher with a directory disambiguation
(use-package! uniquify
  :config
  ;;(setq uniquify-buffer-name-style 'reverse)
  (setq uniquify-buffer-name-style 'forward)
  (setq uniquify-separator "/")
  (setq uniquify-after-kill-buffer-p t) ; rename after killing uniquified
  (setq uniquify-ignore-buffers-re "^\\*") ; don't muck with special buffers
  )

(setq my/persp-disambiguated-buffer-basenames
  '("default.nix" "package.nix"))

(defun my/persp-disambiguated-buffer-name (file-name)
  "Return a readable unique buffer name for FILE-NAME.

Uses `parent/filename` as the first choice. If that name already
exists, prepends additional parent directories until unique."
  (let* ((base-name (file-name-nondirectory file-name))
          (dir-parts
            (nreverse
              (split-string
                (directory-file-name (file-name-directory file-name))
                "/"
                t)))
          (name base-name))
    (when dir-parts
      (setq name (format "%s/%s" (pop dir-parts) base-name)))
    (while (and dir-parts
             (let ((buffer (get-buffer name)))
               (and buffer (not (eq buffer (current-buffer))))))
      (setq name (format "%s/%s" (pop dir-parts) name)))
    (if (let ((buffer (get-buffer name)))
          (and buffer (not (eq buffer (current-buffer)))))
      (abbreviate-file-name file-name)
      name)))

(defun my/rename-disambiguated-buffer ()
  "Rename configured buffers to include parent directory names."
  (when-let* ((file-name (buffer-file-name))
               (base-name (file-name-nondirectory file-name))
               ((member base-name my/persp-disambiguated-buffer-basenames))
               (target-name (my/persp-disambiguated-buffer-name file-name)))
    (unless (string= (buffer-name) target-name)
      (rename-buffer target-name t))))

(defun my/rename-disambiguated-buffers-now ()
  (interactive)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (my/rename-disambiguated-buffer))))

(add-hook 'find-file-hook #'my/rename-disambiguated-buffer)
(add-hook 'after-revert-hook #'my/rename-disambiguated-buffer)

(after! flycheck
  ;; flycheck-next-error will navigate to errors before warnings
  (setq flycheck-navigation-minimum-level 'error))


                                        ;(after! apheleia
                                        ;  (setf (alist-get 'nixfmt apheleia-formatters)
                                        ;        '("nixfmt" "--width=100")))

(after! hl-line
  (setopt hl-line-sticky-flag nil))

(if not-android
  (use-package ligature
    :config
    ;; Enable all Iosevka ligatures in programming modes
    ;; https://github.com/mickeynp/ligature.el/wiki
    (defvar iosevka-ligation-set '("<---" "<--"  "<<-" "<-" "->" "-->" "--->" "<->" "<-->" "<--->" "<---->" "<!--"
                                    "<==" "<===" "<=" "=>" "=>>" "==>" "===>" ">=" "<=>" "<==>" "<===>" "<====>" "<!---"
                                    "<~~" "<~" "~>" "~~>" "::" ":::" "==" "!=" "===" "!=="
                                    ":=" ":-" ":+" "<*" "<*>" "*>" "<|" "<|>" "|>" "+:" "-:" "=:" "<******>" "++" "+++"))
    (defvar berkeley-mono-ligation-set '(; Group A
                                          ".." ".=" "..." "..<" "::" ":::" ":=" "::=" ";;" ";;;" "??" "???"
                                          ".?" "?." ":?" "?:" "?=" "**" "***" "/*" "*/" "/**"
                                        ; Group B
                                          "<-" "->" "-<" ">-" "<--" "-->" "<<-" "->>" "-<<" ">>-" "<-<" ">->"
                                          "<-|" "|->" "-|" "|-" "||-" "<!--" "<#--" "<=" "=>" ">=" "<==" "==>"
                                          "<<=" "=>>" "=<<" ">>=" "<=<" ">=>" "<=|" "|=>" "<=>" "<==>" "||="
                                          "|=" "//=" "/="
                                        ; Group C
                                          "<<" ">>" "<<<" ">>>" "<>" "<$" "$>" "<$>" "<+" "+>" "<+>" "<:" ":<"
                                          "<:<" ">:" ":>" "<~" "~>" "<~>" "<<~" "<~~" "~~>" "~~" "<|" "|>"
                                          "<|>" "<||" "||>" "<|||" "|||>" "</" "/>" "</>" "<*" "*>" "<*>" ":?>"
                                        ; Group D
                                          "#(" "#{" "#[" "]#" "#!" "#?" "#=" "#_" "#_(" "##" "###" "####"
                                        ; Group E
                                          "[|" "|]" "[<" ">]" "{!!" "!!}" "{|" "|}" "{{" "}}" "{{--" "--}}"
                                          "{!--" "//" "///" "!!"
                                        ; Group F
                                          "www" "@_" "&&" "&&&" "&=" "~@" "++" "+++" "/\\" "\\/" "_|_" "||"
                                        ; Group G
                                          "=:" "=:=" "=!=" "==" "===" "=/=" "=~" "~-" "^=" "__" "!=" "!==" "-~"
                                          "--" "---"))
    (defun setup-ligatures-for-font ()
      (let ((font-family (symbol-name (font-get doom-font :family))))
        (cond
          ((and font-family (string-match-p "Iosevka" font-family))
            (message "Setting up ligatures for Iosevka")
            (ligature-set-ligatures 'prog-mode iosevka-ligation-set))

          ((and font-family (string-match-p "Berkeley Mono" font-family))
            (message "Setting up ligatures for Berkeley Mono")
            (ligature-set-ligatures 'prog-mode berkeley-mono-ligation-set))

          (t (message "No specific ligature set for %s" font-family)))))

    (setup-ligatures-for-font)

    ;; Enables ligature checks globally in all buffers. You can also do it per
    ;; mode with `ligature-mode'.
    (global-ligature-mode t)))

(if not-android
  (use-package! consult-flyspell
    :after (flyspell consult)))

(after! dired
  (setq dired-create-destination-dirs 'always))

(if not-android
  (use-package! tramp-rpc
    :after tramp))

;;(if not-android
;;  (use-package! magit-difftastic
;;    :after magit
;;    :config
;;    (magit-difftastic-mode nil)))

(if not-android
  (use-package! treemacs
    :config
    (setq treemacs-missing-project-action 'remove)))

;; The agent CLI fast path is independent of the interactive issue agenda.
(load! "lisp/local-issues-core.el")

(if not-android
  (progn
    (load! "+helpers.el")
    (load! "+my-commands.el")
    (load! "+org.el")
    (load! "+local-issues.el")
    (load! "+ai.el")
    ;;(load! "+assistant.el")
    (load! "+lisp-editing.el")
    (load! "+langs.el")
    (load! "+dust.el")
    (load! "+clojure.el")
    (load! "+emacs-wm.el")
    (load! "+bindings.el")))
(if is-android
  (load! "+android.el"))
