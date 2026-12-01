{
  username,
  profile,
  mainlyRemote,
  isDarwin,
  isLinux,
}: {
  config,
  lib,
  pkgs,
  ...
}: let
  emacs = {nox}: let
    emacsConfig = (import ./emacs-config.nix {inherit mainlyRemote nox isDarwin;}) {inherit pkgs;};
  in
    emacsConfig.emacsBinary;
  k = "${lib.getExe pkgs.kubectl}";
  shellExtras = {
    profileExtra = ''
      if [ -e ''${HOME}/.nix-profile/etc/profile.d/nix.sh ]; then . ''${HOME}/.nix-profile/etc/profile.d/nix.sh; fi
      if [ -e ''${HOME}/.nix-profile/etc/profile.d/hm-session-vars.sh ]; then . ''${HOME}/.nix-profile/etc/profile.d/hm-session-vars.sh; fi
    '';
    shellAliases = {
      emacs = emacs {nox = false;};
      emacs-nox = emacs {nox = true;};
    };
  };
  tmuxSshRefresh = ''
    _sync_tmux_ssh_env() {
      [ -n "$TMUX" ] || return 0

      local tmux_ssh_env
      tmux_ssh_env="$(${lib.getExe pkgs.tmux} show-environment -s 2>/dev/null | ${lib.getExe pkgs.gnugrep} -E '^(unset SSH_|SSH_)')" || return 0
      [ -n "$tmux_ssh_env" ] || return 0

      eval "$tmux_ssh_env"
    }
  '';
in {
  home = {
    sessionPath = [
      "/run/wrappers/bin"
      # This is fundamentally for nix-darwin, given this is not added
      # to the $PATH: https://github.com/LnL7/nix-darwin/issues/922
      "/run/current-system/sw/bin"
    ];
    sessionVariables = {
      COLORTERM = "truecolor";
      EDITOR = emacs {nox = true;};
      LESS = "-FR";
      TERM = "xterm-256color";
    };
    file = lib.mkIf (!mainlyRemote) {
      ".config/ghostty/config".text = ''
        font-family = "JetBrains Mono"
        font-size = "12"
        theme = Dracula
        cursor-color = white
        cursor-style = block
        cursor-style-blink = false
        shell-integration-features = no-cursor
        copy-on-select = clipboard
        window-padding-x = 4
        window-padding-y = 4
      '';
    };
  };
  programs = {
    bash = {
      enable = true;
      initExtra = ''
        ${tmuxSshRefresh}

        PROMPT_COMMAND="_sync_tmux_ssh_env''${PROMPT_COMMAND:+;$PROMPT_COMMAND}"
      '';
      inherit (shellExtras) profileExtra shellAliases;
    };
    bat.enable = true;
    direnv = {
      enable = true;
      enableZshIntegration = true;
      nix-direnv.enable = true;
      # Every git worktree is a new path, so without this each one needs its
      # own `direnv allow` -- and until it gets one, envrc-mode loads nothing
      # and language servers start on the wrong toolchain.
      config.whitelist.prefix = ["${config.home.homeDirectory}/projects/curriedsoftware"];
    };
    emacs = let
      emacsConfig = (import ./emacs-config.nix {
        inherit mainlyRemote isDarwin;
        nox = false;
      }) {inherit pkgs;};
    in {
      enable = true;
      package = emacsConfig.customEmacs;
      extraConfig = ''
        ;; Configure tree-sitter grammar path
        (setq treesit-extra-load-path '("${emacsConfig.treesit-grammars}/lib"))

        ;; Emacs configuration with Nix-managed packages
        ;; All packages are provided by Nix, so no package.el or use-package :ensure needed

        ;; Load use-package for configuration only (packages already installed via Nix)
        (require 'use-package)

        ;;; Basic UI and Editor Settings

        ;; word wrap
        (add-hook 'text-mode-hook 'turn-on-auto-fill)

        ;; calendar
        (setq calendar-week-start-day 1)

        ;; misc -- tmux prefix
        (global-unset-key (kbd "C-z"))

        ;; no menubar, scrollbar or toolbar
        (if (fboundp 'menu-bar-mode) (menu-bar-mode -1))
        (if (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
        (if (fboundp 'tool-bar-mode) (tool-bar-mode -1))

        ;; no welcome screen
        (setq-default inhibit-startup-message t)

        ;; do not break lines
        (setq-default truncate-lines nil)
        (setq-default global-visual-line-mode t)

        ;; Throughput for language servers. rust-analyzer answers with large
        ;; JSON payloads; the stock 4k chunk size makes Emacs read them in
        ;; hundreds of pieces, and the stock 800k GC threshold then collects
        ;; in the middle of parsing them. 1MB is this host's pipe ceiling
        ;; (/proc/sys/fs/pipe-max-size), so asking for more buys nothing, and
        ;; 64MB keeps GC out of the request path without letting individual
        ;; collections grow long enough to feel like a stall.
        (setq read-process-output-max (* 1024 1024))
        (setq gc-cons-threshold (* 64 1024 1024))

        ;; no backups
        (setq-default make-backup-files nil)
        (setq-default auto-save-default nil)

        ;; save last opened files
        (setq desktop-save nil)
        (desktop-save-mode 0)

        ;; auto-revert (enabled globally by magit) should be quiet
        (setq auto-revert-verbose nil)

        ;; line highlight
        (global-hl-line-mode +1)

        ;; remove whitespaces at the end of line
        (add-hook 'before-save-hook 'delete-trailing-whitespace)

        ;; lines and columns
        (line-number-mode 1)
        (column-number-mode 1)

        ;; winner mode
        (winner-mode 1)

        ;; cursor
        (blink-cursor-mode 0)

        ;; writing helpers
        (electric-pair-mode 1)
        (electric-indent-mode 1)

        ;; writing style
        (setq-default tab-width 2)
        (setq-default indent-tabs-mode nil)

        ;; syntax highlighting
        (show-paren-mode 1)
        (setq-default show-paren-delay 0)
        (setq-default show-paren-style 'mixed)

        ;; programming helpers
        (add-hook 'prog-mode-hook
                  (lambda () (global-set-key (kbd "C-c /") 'comment-or-uncomment-region)))
        (add-hook 'prog-mode-hook 'display-line-numbers-mode)

        ;; font
        (set-frame-font "Iosevka-13:Regular")
        (add-to-list 'default-frame-alist '(font . "Iosevka-13:Regular"))
        (set-face-attribute 'default t :font "Iosevka-13:Regular")

        ;;; Package Configuration

        (use-package ace-window
          :bind (("M-o" . ace-window)
                 ("C-x o" . ace-window)
                 ("C-x O" . ace-swap-window)))

        (use-package dumb-jump
          :custom
          (dumb-jump-prefer-searcher 'rg)
          :config
          (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

        (use-package dracula-theme
          :demand t
          :config
          (load-theme 'dracula t))

        (use-package project
          :demand t
          :config
          (setq project-switch-commands 'helm-project))

        (use-package magit
          :demand t
          :defer 3
          :bind (("C-c m l" . magit-log)
                 ("C-c m L" . magit-log-buffer-file)
                 ("C-c m d" . magit-diff)
                 ("C-c m D" . magit-diff-buffer-file)
                 ("C-c m b" . magit-blame)
                 ("C-c m f" . magit-file-dispatch)
                 ("C-c m m" . magit-dispatch)
                 ("C-c m w w" . magit-worktree)
                 ("C-c m w v" . magit-worktree-status)))

        ;; Reviewing worktrees: one tab per worktree, opened on its status and
        ;; its diff against its target. `C-x p k' closes it again, which (with
        ;; lsp-keep-workspace-alive nil) also stops its language server. The bar
        ;; itself stays hidden; switch tabs with `C-x t o' or `C-x t RET'.
        (use-package tab-bar
          :demand t
          :custom
          (tab-bar-show nil))

        (defun ereslibre/review-worktree (dir)
          "Open worktree DIR in its own tab, showing its diff against its target."
          (interactive
           (list (completing-read "Worktree: "
                                  (mapcar #'car (magit-list-worktrees)) nil t)))
          (let ((name (file-name-nondirectory (directory-file-name dir))))
            (if (member name (mapcar (lambda (tab) (alist-get 'name tab)) (tab-bar-tabs)))
                (tab-bar-switch-to-tab name)
              (tab-bar-new-tab)
              (tab-bar-rename-tab name)
              (let ((default-directory (file-name-as-directory dir)))
                (magit-status-setup-buffer dir)
                (magit-diff-range (concat (ereslibre/worktree-target) "...HEAD"))))))
        (global-set-key (kbd "C-c m w r") #'ereslibre/review-worktree)

        (defun ereslibre/read-worktree ()
          "Return the current worktree, or with a prefix argument read one."
          (if current-prefix-arg
              (completing-read "Worktree: " (mapcar #'car (magit-list-worktrees)) nil t)
            (or (magit-toplevel) (user-error "Not inside a git worktree"))))

        (defun ereslibre/worktree-target ()
          "Return the branch the current worktree's branch sits on top of.
        That is the remote's default branch, unless the branch is stacked on
        one checked out in another worktree. Of all of them, the target is
        the one HEAD is the fewest commits ahead of, then the one with the
        fewest commits of its own, the default on a tie. Branches HEAD is not
        ahead of at all are stacked on it, not under it."
          (let* ((default (or (magit-rev-parse "--abbrev-ref" "origin/HEAD") "main"))
                 (current (magit-get-current-branch))
                 target best)
            (dolist (branch (cons default (mapcar (lambda (worktree) (nth 2 worktree))
                                                  (magit-list-worktrees))))
              (let* ((counts (and branch (not (equal branch current))
                                  (magit-git-string "rev-list" "--left-right" "--count"
                                                    (concat branch "...HEAD"))))
                     ;; (HEAD's commits . BRANCH's commits)
                     (ahead (and counts
                                 (pcase-let ((`(,theirs ,ours) (mapcar #'string-to-number
                                                                       (split-string counts))))
                                   (cons ours theirs)))))
                (when (and ahead (> (car ahead) 0)
                           (or (not best)
                               (< (car ahead) (car best))
                               (and (= (car ahead) (car best)) (< (cdr ahead) (cdr best)))))
                  (setq target branch
                        best ahead))))
            (or target default)))

        ;; These only shell out to git, so keep envrc (and with it direnv and
        ;; devenv) from starting in the buffers they create: a worktree can be
        ;; looked at without ever being visited.
        (defvar envrc-global-modes)

        (defun ereslibre/worktree-diff (dir)
          "Show the changes worktree DIR introduces on top of its target."
          (interactive (list (ereslibre/read-worktree)))
          (let* ((default-directory (file-name-as-directory dir))
                 (target (ereslibre/worktree-target))
                 (envrc-global-modes nil))
            (magit-diff-range (concat target "...HEAD"))))

        (defun ereslibre/worktree-log (dir)
          "Show the commits worktree DIR has on top of its target."
          (interactive (list (ereslibre/read-worktree)))
          (let* ((default-directory (file-name-as-directory dir))
                 (target (ereslibre/worktree-target))
                 (envrc-global-modes nil))
            (apply #'magit-log-other (list (concat target "..HEAD")) (magit-log-arguments))))

        (global-set-key (kbd "C-c m w d") #'ereslibre/worktree-diff)
        (global-set-key (kbd "C-c m w l") #'ereslibre/worktree-log)

        ;; From a diff, RET visits a blob (to read) and C-RET the worktree file
        ;; (with envrc and lsp). The same C-RET in a blob makes that jump later.
        (with-eval-after-load 'magit-files
          (define-key magit-blob-mode-map (kbd "C-<return>") #'magit-blob-visit-file)
          (define-key magit-blob-mode-map (kbd "C-j") #'magit-blob-visit-file))

        ;; Review notes for coding agents: a note taken on a diff or a file
        ;; lands in the worktree's AGENT_REVIEW.md (kept out of git through
        ;; the global gitignore). The agent works through it and deletes each
        ;; entry it resolves, so an empty file means the round is done.
        (defun ereslibre/review-file ()
          "Return the current worktree's AGENT_REVIEW.md."
          (expand-file-name "AGENT_REVIEW.md"
                            (or (magit-toplevel) (user-error "Not inside a git worktree"))))

        (defun ereslibre/review--anchor ()
          "Return (FILE LINES REV CODE LANG) describing what point is on."
          (let ((region (use-region-p)))
            (if (derived-mode-p 'magit-mode)
                ;; A region is anchored where it starts: its end usually sits
                ;; at the beginning of the line after the selection.
                (let* ((file (save-excursion
                               (when region (goto-char (region-beginning)))
                               (magit-file-at-point nil t)))
                       (section (save-excursion
                                  (when region (goto-char (region-beginning)))
                                  (magit-current-section)))
                       (hunk (and (magit-section-match 'hunk section) section))
                       (line-at (lambda (pos)
                                  (save-excursion
                                    (goto-char pos)
                                    (magit-diff-hunk-line hunk nil)))))
                  (list file
                        (cond ((and hunk region)
                               (cons (funcall line-at (region-beginning))
                                     (funcall line-at (max (region-beginning) (1- (region-end))))))
                              (hunk
                               (let ((range (oref hunk to-range)))
                                 (cons (car range) (+ (car range) (max 0 (1- (cadr range))))))))
                        (or magit-buffer-revision magit-buffer-diff-range "uncommitted")
                        (cond (region (buffer-substring-no-properties (region-beginning) (region-end)))
                              (hunk (buffer-substring-no-properties (oref hunk start) (oref hunk end))))
                        "diff"))
              (let ((beg (if region (region-beginning) (line-beginning-position)))
                    (end (if region (region-end) (line-end-position))))
                (list (file-relative-name
                       (or buffer-file-name (user-error "Buffer is not visiting a file"))
                       (magit-toplevel))
                      (cons (line-number-at-pos beg)
                            (line-number-at-pos (if (and region (> end beg)) (1- end) end)))
                      (format "working tree at %s" (or (magit-rev-parse "--short" "HEAD") "no commits"))
                      (buffer-substring-no-properties beg end)
                      "")))))

        (defun ereslibre/review-note (note)
          "Append NOTE, anchored at point, to the worktree's AGENT_REVIEW.md.
        The anchor is the active region, or else the hunk at point in a magit
        buffer and the current line in a file buffer."
          (interactive (list (read-string "Review note: ")))
          (when (string-blank-p note)
            (user-error "Empty note"))
          (pcase-let ((`(,file ,lines ,rev ,code ,lang) (ereslibre/review--anchor))
                      (review (ereslibre/review-file)))
            (with-temp-buffer
              (insert (format "## %s%s (%s)\n\n" file
                              (if lines (format ":%d-%d" (car lines) (cdr lines)) "")
                              rev))
              (when code
                (insert (format "```%s\n%s%s```\n\n" lang code
                                (if (string-suffix-p "\n" code) "" "\n"))))
              (insert (string-trim note) "\n\n")
              (write-region nil nil review t 'silent))
            (let ((buffer (get-file-buffer review)))
              (when buffer
                (with-current-buffer buffer (revert-buffer t t t))))
            (deactivate-mark)
            (message "Noted in %s" (abbreviate-file-name review))))

        (defun ereslibre/review-open ()
          "Visit the worktree's AGENT_REVIEW.md."
          (interactive)
          (find-file-other-window (ereslibre/review-file)))

        (global-set-key (kbd "C-c m w n") #'ereslibre/review-note)
        (global-set-key (kbd "C-c m w o") #'ereslibre/review-open)

        (use-package yasnippet
          :demand t
          :config
          (yas-global-mode 1))

        (use-package git-link
          :bind ("C-c g l" . git-link)
          :init
          (setq git-link-use-commit t))

        (use-package company
          :demand t
          :config
          (add-hook 'after-init-hook 'global-company-mode))

        ;; Apply each buffer's direnv environment (PATH, exec-path, ...) so that
        ;; subprocesses like language servers pick up project-pinned toolchains
        ;; (e.g. the Nix/devenv rust-analyzer + matching cargo/rustc) instead of
        ;; whatever Emacs inherited from its launch environment.
        (use-package envrc
          :hook (after-init . envrc-global-mode))

        (use-package lsp-mode
          :demand t
          :custom
          (lsp-eldoc-render-all t)
          (lsp-idle-delay 0.6)
          ;; Root a workspace where project.el already roots it -- the git
          ;; checkout the file belongs to -- instead of where some earlier
          ;; session happened to import.
          (lsp-auto-guess-root t)
          ;; Never prompt "Do you want to watch all files in <dir>?" — always
          ;; watch (assume yes). nil disables the threshold entirely.
          (lsp-file-watch-threshold nil)
          ;; Stop a workspace's server once its last buffer closes, so
          ;; reviewing one worktree after another does not leave a
          ;; rust-analyzer per worktree running.
          (lsp-keep-workspace-alive nil)
          (lsp-inlay-hint-enable t)
          (lsp-rust-analyzer-cargo-watch-command "clippy")
          (lsp-rust-analyzer-display-lifetime-elision-hints-enable "skip_trivial")
          (lsp-rust-analyzer-display-chaining-hints t)
          (lsp-rust-analyzer-display-lifetime-elision-hints-use-parameter-names nil)
          (lsp-rust-analyzer-display-closure-return-type-hints t)
          (lsp-rust-analyzer-display-parameter-hints nil)
          (lsp-rust-analyzer-display-reborrow-hints "never")
          ;; Deliberately NOT setting lsp-imenu-index-symbol-kinds: it is an
          ;; allowlist applied to *containers* as well as to leaves, and
          ;; lsp--imenu-filter-symbols drops a rejected symbol together with
          ;; its entire subtree. rust-analyzer reports an `impl' block as
          ;; SymbolKind Object, so any allowlist omitting Object silently
          ;; hides every method defined inside an impl -- i.e. nearly all of
          ;; the code worth jumping to. helm-imenu narrows interactively
          ;; anyway, so pre-filtering the index only loses information.
          ;; rustc dumps any over-long type from a diagnostic into a
          ;; rust_out.long-type-<hash>.txt file in the compiler's working
          ;; directory (e.g. littering backend/src/services, src/db, ...).
          ;; There is no stable flag to suppress this; the nightly
          ;; -Zwrite-long-types-to-disk=no does, and RUSTC_BOOTSTRAP=1 unlocks
          ;; that -Z flag on a stable toolchain. Scoped here to rust-analyzer's
          ;; own cargo/rustc/clippy invocations via cargo.extraEnv.
          (lsp-rust-analyzer-cargo-extra-env '(:RUSTC_BOOTSTRAP "1" :RUSTFLAGS "-Zwrite-long-types-to-disk=no"))
          :init
          (setq lsp-restart 'interactive)
          :config
          ;; Wherever a language server is running, let it be the only source
          ;; of diagnostics.
          ;;
          ;; Around fifteen built-in major modes unconditionally register a
          ;; Flymake backend that shells out to a standalone linter --
          ;; rust-ts-mode pipes the buffer through `clippy-driver -',
          ;; python-ts-mode runs pyflakes, bash-ts-mode runs shellcheck,
          ;; c-mode runs the compiler, and so on for yaml/ruby/lua/perl/php/
          ;; tex. Next to a language server every one of them is a loss: they
          ;; spawn a process per edit burst, and because they are handed a
          ;; single file rather than the project they report phantom errors
          ;; for anything declared elsewhere in the crate/package.
          ;;
          ;; lsp-diagnostics--enable runs from lsp-configure-hook at depth 0
          ;; and installs lsp-mode's own backend, so append at depth 100 to
          ;; run once that is in place. The `t' tail of the buffer-local hook
          ;; value is left alone: it only pulls in the global value, which
          ;; stays empty here.
          (defun ereslibre/lsp-owns-flymake ()
            "Keep only lsp-mode's Flymake backend in an LSP-managed buffer."
            (when (memq 'lsp-diagnostics--flymake-backend flymake-diagnostic-functions)
              (dolist (backend (copy-sequence flymake-diagnostic-functions))
                (unless (memq backend '(t lsp-diagnostics--flymake-backend))
                  (remove-hook 'flymake-diagnostic-functions backend t)))))
          (add-hook 'lsp-configure-hook #'ereslibre/lsp-owns-flymake 100)

          ;; lsp-file-watch-threshold is nil above, so every directory below
          ;; the root is watched without asking first.
          (dolist (dir '("[/\\\\]vendor\\'"
                         "[/\\\\]\\.direnv\\'"
                         "[/\\\\]\\.devenv\\'"
                         ;; Nested git worktrees belong to their own workspace.
                         "[/\\\\]\\.worktrees\\'"))
            (add-to-list 'lsp-file-watch-ignored-directories dir))
          :hook (
                 (rust-mode . lsp)
                 (rust-ts-mode . lsp)
                 (typescript-ts-mode . lsp)
                 (tsx-ts-mode . lsp)
                 (javascript-ts-mode . lsp)
                 (python-ts-mode . lsp)
                 (go-ts-mode . lsp)
                 (bash-ts-mode . lsp)))

        (use-package helm-lsp
          :after (helm lsp-mode)
          :commands (helm-lsp-workspace-symbol helm-lsp-global-workspace-symbol)
          :bind (:map lsp-mode-map
                      ([remap xref-find-apropos] . helm-lsp-workspace-symbol)
                      ("C-c s" . helm-lsp-workspace-symbol)
                      ("C-c S" . helm-lsp-global-workspace-symbol)))

        (use-package lsp-ui
          :after lsp-mode
          :hook (lsp-mode . lsp-ui-mode)
          :custom
          (lsp-ui-doc-enable t)
          (lsp-ui-doc-position 'at-point)
          (lsp-ui-doc-show-with-cursor nil)
          (lsp-ui-doc-show-with-mouse nil)
          (lsp-ui-sideline-enable t)
          (lsp-ui-sideline-show-hover nil)
          (lsp-ui-sideline-show-diagnostics t)
          (lsp-ui-sideline-show-code-actions t)
          (lsp-ui-imenu-auto-refresh t)
          (lsp-ui-imenu-kind-position 'top)
          :bind (:map lsp-mode-map
                      ;; lsp-mode-map is a minor mode map, so it shadows the
                      ;; global binding in every LSP buffer. Keep M-i on the
                      ;; filterable helm candidate list and give the lsp-ui
                      ;; sidebar tree its own key.
                      ("M-i" . helm-imenu)
                      ("C-c i" . lsp-ui-imenu)
                      ("M-." . lsp-ui-peek-find-definitions)
                      ("M-?" . lsp-ui-peek-find-references)
                      ("C-c h" . lsp-ui-doc-glance))
          :config
          (with-eval-after-load 'lsp-ui-imenu
            (define-key lsp-ui-imenu-mode-map (kbd "n") #'next-line)
            (define-key lsp-ui-imenu-mode-map (kbd "p") #'previous-line)))

        ;; Tree-sitter: Emacs 31 has built-in support for enabling tree-sitter
        ;; based major modes, so the external treesit-auto package is no longer
        ;; needed. Setting treesit-enabled-modes to t turns on every available
        ;; *-ts-mode and remaps the classic modes to them (via setopt, which
        ;; runs the defcustom :set that populates major-mode-remap-alist).
        (setopt treesit-enabled-modes t)
        ;; Grammars are provided by Nix via treesit-extra-load-path (set above),
        ;; so never fetch or build them at runtime.
        (setopt treesit-auto-install-grammar 'never)

        (use-package treesit-fold
          :demand t
          :config
          (global-treesit-fold-mode 1))

        (use-package undo-tree
          :demand t
          :config
          (setq undo-tree-auto-save-history nil)
          :custom
          (global-undo-tree-mode 1))

        (use-package browse-kill-ring
          :demand t
          :config
          (browse-kill-ring-default-keybindings))

        (use-package powerline
          :demand t
          :config
          (setq powerline-default-separator 'wave)
          (powerline-default-theme))

        (use-package rainbow-delimiters
          :demand t
          :config
          (add-hook 'prog-mode-hook 'rainbow-delimiters-mode))

        (use-package rg
          :demand t
          :custom
          (rg-executable "${lib.getExe pkgs.ripgrep}"))

        (use-package helm
          :demand t
          :bind (("C-x C-f" . helm-find-files)
                 ("M-x" . helm-M-x)
                 ("C-c o" . helm-occur)
                 ([remap occur] . helm-occur)
                 ([remap list-buffers] . helm-buffers-list)
                 ([remap dabbrev-expand] . helm-dabbrev))
          :config
          (require 'helm-imenu)
          (require 'helm-project)
          (helm-mode 1)
          (helm-autoresize-mode t)
          (global-set-key (kbd "M-i") 'helm-imenu)
          (define-key helm-map (kbd "<tab>") 'helm-execute-persistent-action)
          (define-key helm-map (kbd "C-i") 'helm-execute-persistent-action)
          (define-key helm-map (kbd "C-z")  'helm-select-action))

        (use-package speedbar
          :bind (("C-c n" . speedbar)
                 ("C-c t" . speedbar-get-focus))
          :config
          ;; Emacs 31.1+ can show the speedbar as a side window in the current
          ;; frame instead of a dedicated frame; the latter is unusable under
          ;; emacs-nox.
          (setq speedbar-prefer-window t)
          (setq speedbar-window-side 'left)
          (setq speedbar-window-default-width 30)
          (setq speedbar-update-flag t)
          (setq speedbar-show-unknown-files t)
          (setq speedbar-use-images nil))

        (use-package org
          :demand t
          :bind (("C-c l" . org-store-link)
                 ("C-c a" . org-agenda)
                 ("C-c c" . org-capture)
                 ("C-c C-o" . org-open-at-point)
                 ("C-c ," . org-insert-structure-template))
          :config
          (setq org-directory "~/.org")
          (setq org-agenda-files '("~/.org/habits.org"
        			                     "~/.org/curried-software.org"
        			                     "~/.org/inbox.org"
        			                     "~/.org/journal.org"
        			                     "~/.org/notes.org"
        			                     "~/.org/papers.org"
        			                     "~/.org/projects.org"
        			                     "~/.org/reminders.org"
        			                     "~/.org/someday.org"
        			                     "~/.org/tickler.org"))
          (setq org-agenda-text-search-extra-files
        	      (append (directory-files-recursively "~/.org" "\.org$")
        		            (directory-files-recursively "~/.org" "\.org_archive$")))
          (setq org-log-repeat 'note)
          (setq org-agenda-span 'day)
          (setq org-agenda-start-on-weekday nil)
          (setq org-refile-use-outline-path 'file)
          (setq org-outline-path-complete-in-steps nil)
          (defun update-org-refile-files (ignored)
            (setq org-refile-files (file-expand-wildcards "~/.org/*.org")))
          (update-org-refile-files nil)
          (setq org-refile-targets '((org-refile-files :maxlevel . 3)))
          (setq org-todo-keywords '((sequence "TODO(t)" "DOING(g!)" "WAIT(w@/!)" "|" "DONE(d@/!)" "CANCELLED(c@/!)")))
          (setq org-capture-templates
        	      '(("t" "TODO"
        	         entry (file "~/.org/inbox.org")
        	         "* TODO %i%?\n  %U"
        	         :empty-lines 0)
        	        ("T" "Tickler"
        	         entry (file "~/.org/tickler.org")
        	         "* %i%?\n  %U"
        	         :empty-lines 0)
        	        ("n" "Note"
        	         entry (file "~/.org/notes.org")
        	         "* %?"
        	         :empty-lines 0)
        	        ("j" "Journal Entry"
        	         entry (file+datetree "~/.org/journal.org")
        	         "* %<%H:%M> %?"
        	         :empty-lines 0)
        	        ))
          (setq org-agenda-custom-commands
        	      '(("A" "All"
        	         ((agenda "" ((org-agenda-start-day nil) (org-agenda-span 'day)))
         	          (tags-todo "+personal" ((org-agenda-files '("~/.org/projects.org"))))
        	          (tags-todo "+work" ((org-agenda-files '("~/.org/projects.org" "~/.org/curried-software.org"))))
        	          (tags-todo "+hacking" ((org-agenda-files '("~/.org/projects.org"))))))
        	        ("o" "Office"
        	         ((agenda "" ((org-agenda-start-day nil) (org-agenda-span 'day)))
        	          (tags-todo "+work" ((org-agenda-files '("~/.org"))))))
        	        ("p" "Personal"
        	         ((agenda "" ((org-agenda-start-day nil) (org-agenda-span 'day)))
        	          (tags-todo "+personal" ((org-agenda-files '("~/.org/projects.org")))))
        	         ((org-agenda-tag-filter-preset '("+personal"))))
        	        ("h" "Hacking"
        	         ((agenda "" ((org-agenda-start-day nil) (org-agenda-span 'day)))
        	          (tags-todo "+hacking" ((org-agenda-files '("~/.org/projects.org")))))
        	         ((org-agenda-tag-filter-preset '("+hacking"))))
        	        ("l" "Logbook"
        	         ((tags "+logbook" ((org-agenda-files '("~/.org")))))
        	         ((org-agenda-tag-filter-preset '("+work"))))
        	        ("w" "Weekly review"
        	         ((agenda "" ((org-agenda-start-day nil)
        			                  (org-agenda-span 'week)))
        	          (tags-todo "+work" ((org-agenda-files '("~/.org/projects.org" "~/.org/curried-software.org"))))
        	          (tags-todo "+personal" ((org-agenda-files '("~/.org/projects.org"))))
        	          (tags-todo "+hacking" ((org-agenda-files '("~/.org/projects.org"))))
        	          (tags "+someday" ((org-agenda-files '("~/.org/someday.org"))))))))
          (require 'org-journal)
          (require 'org-agenda)
          (add-to-list 'org-modules 'org-habit)
          (add-hook 'before-save-hook (lambda ()
                                        (when (eq major-mode 'org-mode) (org-align-tags t))))
          (require 'ob-shell)
          (org-babel-do-load-languages
           'org-babel-load-languages
           '((shell . t))))

        (use-package perfect-margin
          :demand t
          :custom
          (perfect-margin-visible-width 128)
          :config
          (perfect-margin-mode 1))

        ;; Load custom file if it exists
        (setq custom-file (expand-file-name "custom.el" user-emacs-directory))
        (when (file-exists-p custom-file)
          (load custom-file))
      '';
    };
    fzf = {
      enable = true;
      tmux.enableShellIntegration = true;
      enableZshIntegration = true;
    };
    delta = {
      enable = true;
      enableGitIntegration = true;
    };
    git = {
      enable = true;
      signing.format = "openpgp";
      settings = {
        alias = {
          d = "diff";
          ds = "!sh -c 'git diff $1 | ${lib.getExe pkgs.delta} --side-by-side'";
          ci = "commit";
          st = "status";
          co = "checkout";
          br = "branch";
        };
        user = {
          name = "Rafael Fernández López";
          email =
            if profile == "personal"
            then "ereslibre@ereslibre.es"
            else "ereslibre@curried.software";
        };
        color.ui = "auto";
        core.excludesfile = "${./assets/git/gitignore}";
        delta.navigate = true;
        github.user = "ereslibre";
        init.defaultBranch = "main";
        pull = {
          ff = "only";
          rebase = true;
        };
        push.default = "simple";
        rerere = {
          enabled = true;
          autoUpdate = true;
        };
        commit.gpgSign = true;
        tag.gpgSign = true;
      };
    };
    htop = {
      enable = true;
      settings.color_scheme = 6;
    };
    jq.enable = true;
    less.enable = true;
    pandoc.enable = true;
    ripgrep.enable = true;
    ssh = let
      mapWithDomain = host: {
        "${host}" = {
          HostName = "${host}.ereslibre.net";
        };
      };
    in {
      enable = true;
      enableDefaultConfig = false;
      extraConfig = ''
        Include config.d/*
      '';
      settings =
        {
          "ereslibre-1.oracle.cloud ereslibre-2.oracle.cloud" = {
            User = "ubuntu";
          };
          "hulk hulk.ereslibre.net nuc-1 nuc-1.ereslibre.net nuc-2 nuc-2.ereslibre.net nuc-3 nuc-3.ereslibre.net" = lib.mkIf isDarwin {
            # Multiplex every connection to a host over one master, so
            # every session shares the same forwards for as long as the
            # master lives, and tmux does not keep pointing at a stale
            # SSH_AUTH_SOCK.
            ControlMaster = "auto";
            ControlPath = "~/.ssh/cm-%C";
            ControlPersist = "4h";
          };
          # Forward the GPG agent only from connections tagged `gpg`,
          # which is what the interactive `ssh` alias passes (`-P gpg`).
          # The remote binds the socket with StreamLocalBindUnlink, so
          # any connection that requests the forward outside the master
          # (TRAMP and other tools with their own ControlPath) unlinks
          # the master's socket, binds its own, and leaves it dead when
          # it exits: the master's listener survives with no file, and
          # gpg reports "no gpg-agent running" until the master is torn
          # down. `originalhost` is what was typed, so this does not
          # depend on the HostName blocks being read first.
          "Match originalhost hulk,hulk.ereslibre.net,nuc-1,nuc-1.ereslibre.net,nuc-2,nuc-2.ereslibre.net,nuc-3,nuc-3.ereslibre.net tagged gpg" = lib.mkIf isDarwin {
            RemoteForward = "/run/user/1000/gnupg/S.gpg-agent /Users/${username}/.gnupg/S.gpg-agent.extra";
          };
          "10.0.1.*".StrictHostKeyChecking = "no";
          "10.0.2.*".StrictHostKeyChecking = "no";
          "10.0.3.*".StrictHostKeyChecking = "no";
          "10.0.4.*".StrictHostKeyChecking = "no";
          "192.168.*".StrictHostKeyChecking = "no";
          "*" = {
            Compression = true;
            ForwardAgent = true;
            ForwardX11 = false;
            ServerAliveCountMax = 10;
            ServerAliveInterval = 20;
          };
        }
        // (mapWithDomain "hulk")
        // (mapWithDomain "nuc-1")
        // (mapWithDomain "nuc-2")
        // (mapWithDomain "nuc-3");
    };
    starship = {
      enable = true;
      enableZshIntegration = true;
      settings = {kubernetes = {disabled = false;};};
    };
    tmux = {
      enable = true;
      aggressiveResize = true;
      clock24 = true;
      keyMode = "emacs";
      shortcut = "z";
      terminal = "xterm";
      plugins = with pkgs.tmuxPlugins; [
        sensible
        yank
        {
          plugin = dracula;
          extraConfig = ''
            # Enable clipboard through tmux in remote session
            set -as terminal-features ',xterm-256color:clipboard'

            set -as extended-keys on

            set -g @dracula-show-powerline true
            set -g @dracula-cpu-display-load true
            set -g @dracula-show-left-icon "#h"
            set -g @dracula-left-icon-padding 0
            set -g @dracula-show-flags true
            set -g @dracula-refresh-rate 60
            set -g @dracula-plugins "time"
            set -g @dracula-show-timezone false
            set -g @dracula-military-time true
            # Session name as its own (muted) powerline segment, left of the time one
            set -g @dracula-time-colors "gray white"
            # Unnamed sessions only have a number: label them so it doesn't look like a stray digit
            set -g @dracula-time-format "#{?#{m/r:[^0-9],#S},#S,session #S} #[fg=#6272a4]#[fg=#f8f8f2]#[bg=#6272a4] %a %m/%d %H:%M"
          '';
        }
      ];
      extraConfig =
        ''
          set -g default-terminal "tmux-256color"
        ''
        + ''
          set -gu default-command
          set -g default-shell "$SHELL"
          set -g mouse on

          bind Space copy-mode
          bind C-Space copy-mode
          bind v split-window -h
          bind C-v split-window -h
          bind s split-window -v
          bind C-s split-window -v
          bind-key b choose-tree
          bind-key q kill-window
          bind-key C-q kill-window
          bind-key x kill-pane
          bind-key C-x kill-pane
          bind-key z resize-pane -Z
        '';
    };

    zsh = {
      enable = true;
      enableCompletion = false;
      envExtra = ''
        export GIT_EDITOR="${emacs {nox = true;}}"
        export GOPATH="${config.home.homeDirectory}/.go"
        export PATH="${config.home.homeDirectory}/.bin:${config.home.homeDirectory}/.global-npm/bin:${config.home.homeDirectory}/.go/bin:${config.home.homeDirectory}/.cargo/bin:''${PATH}"
        export GPG_TTY="$(tty)"
        export LANG="en_US.UTF-8"
        export LANGUAGE="en_US.UTF-8"
        export LC_ALL="en_US.UTF-8"
      '';
      initContent = lib.mkBefore ''
        ${tmuxSshRefresh}

        autoload -Uz add-zsh-hook
        add-zsh-hook precmd _sync_tmux_ssh_env

        # This avoids MacOS from destroying Nix on every OS update.
        #   https://github.com/NixOS/nix/issues/3616
        if [ -e '/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh' ]; then
          source '/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh'
        fi

        copy-gpg-pubring() {
          scp ~/.gnupg/pubring.kbx "$1":/home/${username}/.gnupg/
        }
        refresh-gpg-card() {
          gpg-connect-agent "scd serialno" "learn --force" /bye
        }
        superclear() {
          # clear and empty scrollback
          printf "\033[H\033[2J\033[3J"
        }
        key-token() {
          ${lib.getExe pkgs.yubikey-manager} --device "$1" oath accounts code | grep -i "$2"
        }
        nixity-new() {
          nix flake new -t github:ereslibre/nixities#"$1"
        }
        nixity-shell() {
          shell_args=()
          for arg in "$@"; do
            shell_args+=("github:ereslibre/nixities#$arg")
          done
          nix shell $EXTRA_ARGS "''${shell_args[@]}" -c zsh
        }
        nixity-shell-offline() {
          EXTRA_ARGS="''${EXTRA_ARGS:---offline}" nixity-shell $1 ''${@:2}
        }
        nixity-develop() {
          nix develop $EXTRA_ARGS github:ereslibre/nixities#$1
        }
        nixity-develop-offline() {
          EXTRA_ARGS="''${EXTRA_ARGS:---offline}" nixity-develop $1 ''${@:2}
        }
        nixity-run() {
          nix run $EXTRA_ARGS github:ereslibre/nixities#$1 ''${@:2}
        }
        nixity-run-offline() {
          EXTRA_ARGS="''${EXTRA_ARGS:---offline}" nixity-run $1 ''${@:2}
        }
        sri() {
          local algo="''${2:-sha256}"
          nix hash to-sri "$algo":$(nix-prefetch-url --type "$algo" $EXTRA_ARGS "$1")
        }
        token() {
          local result
          result="$(key-token "$(${lib.getExe pkgs.yubikey-manager} list --serials | head -n1)" "$1")"
          if [ -n "$2" ]; then
            result="$(printf '%s\n' "$result" | grep -i "$2")"
          fi
          printf '%s\n' "$result"
          ${lib.optionalString isDarwin ''
          # On macOS, if there is exactly one match, copy its code to the clipboard.
          if [ "$(printf '%s\n' "$result" | grep -c .)" -eq 1 ]; then
            local code
            code="$(printf '%s\n' "$result" | awk '{print $NF}')"
            case "$code" in
              "" | *[!0-9]*) ;;
              *)
                printf '%s' "$code" | pbcopy
                printf 'Copied to clipboard\n' >&2
                ;;
            esac
          fi
        ''}
        }
        shiori-list() {
          ${k} exec deployment/shiori -n shiori -- shiori print -l "$@"
        }
        shiori-search() {
          ${k} exec deployment/shiori -n shiori -- shiori print -l "''${@:2}" -s "$1"
        }
        ,() {
          nixity-run $1 -- "''${@:2}"
        }
        ,,() {
          nixity-develop "$@"
        }
        ,,,() {
          local targetdir=$(mktemp -d)
          pushd "$targetdir" > /dev/null
          ${lib.getExe pkgs.dhall} text <<< "${./assets/config.dhall} { derivations = \"$@\" }" > flake.nix
          popd > /dev/null
          nix develop $EXTRA_ARGS "$targetdir"
          rm -rf "$targetdir"
        }
      '';
      oh-my-zsh.enable = true;
      shellAliases =
        {
          inherit k;

          diff = "${lib.getExe' pkgs.diffutils "diff"} -u --color=auto";
          dive = "${lib.getExe pkgs.dive} --source=podman";
          dir = "${lib.getExe' pkgs.coreutils "dir"} --color=auto";
          grep = "${lib.getExe pkgs.gnugrep} --color=auto";
          l = "${lib.getExe' pkgs.coreutils "ls"} --color=auto -CF";
          ll = "${lib.getExe' pkgs.coreutils "ls"} --color=auto -alF";
          la = "${lib.getExe' pkgs.coreutils "ls"} --color=auto -A";
          ls = "${lib.getExe' pkgs.coreutils "ls"} --color=auto";
          vdir = "${lib.getExe' pkgs.coreutils "vdir"} --color=auto";
        }
        // lib.optionalAttrs isDarwin {
          # Only an interactive ssh forwards the GPG agent; see the
          # `tagged gpg` match block in `programs.ssh`.
          ssh = "ssh -P gpg";
        }
        // shellExtras.shellAliases;
      inherit (shellExtras) profileExtra;
    };
  };

  services = {
    emacs.enable = isLinux;
    ssh-agent.enable = isLinux;
  };
}
