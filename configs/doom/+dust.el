;;; $DOOMDIR/+dust.el --- DUST and RON from a Stardust checkout -*- lexical-binding: t; -*-

;; Uses dust-mode and ron-mode straight from the mentat repository's
;; tools/org/vendor directory, with grammars and CLI built from the same
;; checkout. Formats complete .dust and .ron buffers with `stardust fmt'.
;;
;; M-x my/dust-dev-load   reload the modes from the checkout into this Emacs
;; M-x my/dust-dev-build  rebuild grammars and CLI with Nix, then reload
;;
;; From a shell: emacsclient --eval '(my/dust-dev-load)'

(require 'treesit)

(defvar apheleia-formatters)
(defvar apheleia-mode-alist)

(defvar my/dust-dev-root (expand-file-name "~/src/git.bitflip.ai/stardustdb/mentat")
  "Stardust (mentat) checkout that provides the modes and grammars.")

(defvar my/dust-dev-out (expand-file-name "~/.local/share/stardust-dev")
  "Directory with Nix out-links for the grammars and the CLI.")

(defconst my/dust-dev-packages '("dust-grammar" "ron-grammar" "stardust")
  "Flake packages that `my/dust-dev-build' builds into `my/dust-dev-out'.")

(defconst my/dust-dev-files
  '(("tools/org/vendor/emacs-ron-mode" "ron-mode")
    ("tools/org/vendor/emacs-dust-mode" "dust-mode" "dust-bencode" "dust-repl"))
  "Directories under `my/dust-dev-root' and their libraries, in load order.")

(defvar my/stardust-executable
  (let ((link (expand-file-name "stardust/bin/stardust" my/dust-dev-out)))
    (if (file-executable-p link) link "stardust"))
  "Stardust CLI used for formatting. Build it with `my/dust-dev-build'.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Modes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun my/dust-dev--setup-paths ()
  "Put the checkout's mode directories and grammars ahead of other copies.
The grammar directories go first because nixpkgs ships an unrelated
tree-sitter-ron (Rusty Object Notation) under the same language name."
  (dolist (entry my/dust-dev-files)
    (let ((dir (expand-file-name (car entry) my/dust-dev-root)))
      (setq load-path (cons dir (delete dir load-path)))))
  (dolist (pkg '("ron-grammar" "dust-grammar"))
    (let ((dir (expand-file-name (concat pkg "/lib") my/dust-dev-out)))
      (when (file-directory-p dir)
        (setq treesit-extra-load-path (cons dir (delete dir treesit-extra-load-path)))))))

(defun my/dust-dev-load ()
  "Load the checkout's ron-mode and dust-mode, replacing loaded versions.
Buffers in either mode, or visiting .dust or .ron files, restart their
major mode to pick up the new definitions."
  (interactive)
  (unless (file-directory-p my/dust-dev-root)
    (user-error "No Stardust checkout at %s" my/dust-dev-root))
  (my/dust-dev--setup-paths)
  (dolist (entry my/dust-dev-files)
    (dolist (lib (cdr entry))
      (load (expand-file-name lib (expand-file-name (car entry) my/dust-dev-root)) nil t)))
  (let (restarted)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (cond
         ((memq major-mode '(dust-mode ron-mode))
          (funcall major-mode)
          (push buffer restarted))
         ((and buffer-file-name (string-match-p "\\.\\(dust\\|ron\\)\\'" buffer-file-name))
          (set-auto-mode)
          (push buffer restarted)))))
    (message "Loaded dust-mode and ron-mode from %s%s (restarted %d buffers)%s"
             my/dust-dev-root
             (let ((rev (ignore-errors
                          (car (process-lines "git" "-C" my/dust-dev-root
                                              "rev-parse" "--short" "HEAD")))))
               (if rev (format " at %s" rev) ""))
             (length restarted)
             (if (and (treesit-language-available-p 'dust) (treesit-language-available-p 'ron))
                 ""
               ". Grammar missing: run M-x my/dust-dev-build"))))

(defun my/dust-dev-build ()
  "Build the grammars and CLI from the checkout with Nix, then reload the modes.
Emacs cannot replace a grammar it has already loaded. Restart Emacs to
use a rebuilt grammar."
  (interactive)
  (make-directory my/dust-dev-out t)
  (let* ((default-directory (file-name-as-directory my/dust-dev-root))
         (buffer (get-buffer-create "*stardust-dev-build*"))
         (script (mapconcat
                  (lambda (pkg)
                    (format "nix build %s --out-link %s"
                            (shell-quote-argument (concat ".#" pkg))
                            (shell-quote-argument (expand-file-name pkg my/dust-dev-out))))
                  my/dust-dev-packages " && ")))
    (with-current-buffer buffer (erase-buffer))
    (make-process
     :name "stardust-dev-build"
     :buffer buffer
     :command (list "sh" "-c" script)
     :sentinel (lambda (process _event)
                 (when (memq (process-status process) '(exit signal))
                   (if (zerop (process-exit-status process))
                       (my/dust-dev-load)
                     (display-buffer (process-buffer process))
                     (message "Stardust dev build failed, see *stardust-dev-build*")))))
    (message "Building %s..." (string-join my/dust-dev-packages ", "))))

;; Make .dust and .ron files open in the checkout's modes without loading them yet.
(when (file-directory-p my/dust-dev-root)
  (my/dust-dev--setup-paths)
  (autoload 'dust-mode "dust-mode" nil t)
  (autoload 'ron-mode "ron-mode" nil t)
  (add-to-list 'auto-mode-alist '("\\.dust\\'" . dust-mode))
  (add-to-list 'auto-mode-alist '("\\.ron\\'" . ron-mode)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Formatting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; `stardust fmt' keeps key order and comments, and rejects invalid input.

(defvar-local my/dust-format-source-buffer nil
  "Source buffer recorded when DUST or RON mode starts.
Doom copies buffer-local values when it formats a selection in a
temporary buffer.")

(defun my/dust-format-source-setup ()
  "Record the source buffer to distinguish copied fragments."
  (setq-local my/dust-format-source-buffer (current-buffer)))

(defun my/dust-format-fmt-argument ()
  "Return the fmt subcommand only for a complete DUST or RON buffer."
  (unless (and (derived-mode-p 'dust-mode 'ron-mode)
               (eq my/dust-format-source-buffer (current-buffer))
               (not buffer-read-only)
               (not (buffer-narrowed-p))
               (not (buffer-base-buffer))
               (not (bound-and-true-p org-src-mode))
               (not (bound-and-true-p +format-region-range)))
    (user-error "Format an editable, complete DUST or RON buffer, not a region or embedded block"))
  "fmt")

(add-hook 'dust-mode-hook #'my/dust-format-source-setup)
(add-hook 'ron-mode-hook #'my/dust-format-source-setup)

(with-eval-after-load 'apheleia
  (dolist (entry `((stardust-dust . (my/stardust-executable (my/dust-format-fmt-argument)
                                     "-" "--from" "dust"))
                   (stardust-ron . (my/stardust-executable (my/dust-format-fmt-argument)
                                    "-" "--from" "ron"))))
    (unless (assq (car entry) apheleia-formatters)
      (push entry apheleia-formatters)))
  (dolist (entry '((dust-mode . stardust-dust) (ron-mode . stardust-ron)))
    (unless (assq (car entry) apheleia-mode-alist)
      (push entry apheleia-mode-alist))))
