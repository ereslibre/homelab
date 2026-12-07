;;; agent-review.el --- Review comments for coding agents -*- lexical-binding: t -*-

;; Reviewing an agent's worktree from magit: a comment taken on a line, a
;; region, a hunk, a file or the change as a whole lands in an org file that
;; belongs to the worktree but lives outside it (see agent-review-file.nix).
;; The agent's `address-review' skill works through that file, deleting each
;; entry it resolves and the file itself once none are left. Entries it could
;; not settle come back as QUESTION, and show up in the status buffer.
;;
;; The file is disposable: besides the agent deleting it, files whose worktree
;; is gone are pruned here, and `ereslibre/review-discard' drops one by hand.

(require 'magit)

(defvar envrc-global-modes)

(defvar ereslibre/review-file-command "agent-review-file"
  "Program printing the review file of the worktree it is run in.")

(defvar ereslibre/review--files (make-hash-table :test #'equal)
  "Review file of each worktree asked about so far.")

(defun ereslibre/review-root ()
  "Return the current worktree."
  (or (magit-toplevel) (user-error "Not inside a git worktree")))

(defun ereslibre/review-file (&optional root)
  "Return the review file of worktree ROOT, the current one by default."
  (let ((root (or root (ereslibre/review-root))))
    (or (gethash root ereslibre/review--files)
        (puthash root
                 (let ((default-directory root))
                   (car (process-lines ereslibre/review-file-command)))
                 ereslibre/review--files))))

(defun ereslibre/review--entries (review)
  "Return the open entries of file REVIEW as (STATE . TITLE) pairs."
  (when (file-exists-p review)
    (with-temp-buffer
      (insert-file-contents review)
      (let ((case-fold-search nil)
            entries)
        (while (re-search-forward "^\\* \\(TODO\\|QUESTION\\) \\(.*\\)$" nil t)
          (push (cons (match-string 1) (match-string 2)) entries))
        (nreverse entries)))))

;;; Anchors

;; An anchor is (FILE LINES REVISION CODE LANG): what a comment is about.
;; FILE is nil for a comment on the change as a whole, LINES (a (FIRST . LAST)
;; pair) and CODE are nil for one on a whole file.

(defun ereslibre/review--span ()
  "Return the (BEG . END) positions of the lines the region or point covers."
  (let* ((region (use-region-p))
         (beg (if region (region-beginning) (point)))
         ;; A region usually ends at the start of the line after it.
         (end (if region (max beg (1- (region-end))) (point))))
    (cons (save-excursion (goto-char beg) (line-beginning-position))
          (save-excursion (goto-char end) (line-end-position)))))

(defun ereslibre/review--magit-anchor ()
  "Return the anchor for point or the region in a magit buffer."
  (pcase-let* ((`(,beg . ,end) (ereslibre/review--span))
               (section (save-excursion (goto-char beg) (magit-current-section)))
               (hunk (and (magit-section-match 'hunk section) section))
               (file (save-excursion (goto-char beg) (magit-file-at-point)))
               (rev (or magit-buffer-revision
                        magit-buffer-diff-range
                        (pcase (ignore-errors (magit-diff-type section))
                          ('staged "staged changes")
                          ('unstaged "unstaged changes"))
                        "working tree"))
               (line-at (lambda (pos)
                          (save-excursion
                            (goto-char pos)
                            (magit-diff-hunk-line hunk nil)))))
    (cond ((not hunk)
           (list file nil rev nil nil))
          ;; On a hunk's heading: the hunk as a whole.
          ((and (not (use-region-p)) (< (point) (oref hunk content)))
           (let* ((range (oref hunk to-range))
                  (first (car range)))
             (list file
                   (cons first (+ first (max 0 (1- (or (cadr range) 1)))))
                   rev
                   (buffer-substring-no-properties (oref hunk start) (oref hunk end))
                   "diff")))
          (t
           (list file
                 (cons (funcall line-at beg) (funcall line-at end))
                 rev
                 (buffer-substring-no-properties beg end)
                 "diff")))))

(defun ereslibre/review--file-anchor ()
  "Return the anchor for point or the region in a file or blob buffer."
  (pcase-let ((`(,beg . ,end) (ereslibre/review--span)))
    (list (magit-file-relative-name)
          (cons (line-number-at-pos beg t) (line-number-at-pos end t))
          (or magit-buffer-revision "working tree")
          (buffer-substring-no-properties beg end)
          (replace-regexp-in-string "\\(-ts\\)?-mode\\'" "" (symbol-name major-mode)))))

(defun ereslibre/review--anchor (whole)
  "Return the anchor for point or the region.
With WHOLE, anchor at the file rather than at lines of it."
  (let ((anchor (cond ((derived-mode-p 'magit-mode)
                       (ereslibre/review--magit-anchor))
                      ((derived-mode-p 'dired-mode)
                       (let ((file (dired-get-filename nil t)))
                         (list (and file (file-relative-name file (magit-toplevel)))
                               nil "working tree" nil nil)))
                      ((magit-file-relative-name)
                       (ereslibre/review--file-anchor))
                      (t
                       (list nil nil "working tree" nil nil)))))
    (if whole
        (list (car anchor) nil (nth 2 anchor) nil nil)
      anchor)))

(defun ereslibre/review--title (file lines)
  "Return the title of an entry about LINES of FILE."
  (cond ((not file) "General")
        ((not lines) file)
        ((= (car lines) (cdr lines)) (format "%s:%d" file (car lines)))
        (t (format "%s:%d-%d" file (car lines) (cdr lines)))))

;;; Writing comments

(defvar-local ereslibre/review--target nil
  "The (REVIEW ROOT ANCHOR) the comment being composed is for.")

(defvar-keymap ereslibre/review-compose-mode-map
  "C-c C-c" #'ereslibre/review-compose-finish
  "C-c C-k" #'ereslibre/review-compose-abort)

(define-minor-mode ereslibre/review-compose-mode
  "Minor mode for the buffer a review comment is written in."
  :lighter " Review")

(defun ereslibre/review-comment (&optional whole)
  "Write a comment for the agent working on this worktree.
The comment is about the active region, or else about what point is on:
in a magit buffer a diff line, a hunk (on its heading), a file (on its
heading) or the change as a whole (anywhere else); in a file or blob
buffer the current line; in dired the file at point. With a prefix
argument WHOLE it is about the file rather than about lines of it."
  (interactive "P")
  (let* ((root (ereslibre/review-root))
         (anchor (ereslibre/review--anchor whole))
         (target (list (ereslibre/review-file root) root anchor)))
    (deactivate-mark)
    (pop-to-buffer (generate-new-buffer "*review comment*")
                   '(display-buffer-below-selected (window-height . 10)))
    ;; Nothing here needs the worktree's direnv environment.
    (let ((envrc-global-modes nil))
      (org-mode))
    (ereslibre/review-compose-mode 1)
    (setq ereslibre/review--target target
          header-line-format
          (format " Comment on %s -- C-c C-c to save, C-c C-k to discard"
                  (ereslibre/review--title (car anchor) (cadr anchor))))))

(defun ereslibre/review-compose-finish ()
  "Save the comment being composed."
  (interactive)
  (let ((note (string-trim (buffer-substring-no-properties (point-min) (point-max))))
        (target ereslibre/review--target))
    (when (string-empty-p note)
      (user-error "Empty comment"))
    (quit-window t)
    (apply #'ereslibre/review--append note target)))

(defun ereslibre/review-compose-abort ()
  "Discard the comment being composed."
  (interactive)
  (quit-window t)
  (message "Comment discarded"))

(defun ereslibre/review--append (note review root anchor)
  "Append NOTE about ANCHOR to REVIEW, the review file of worktree ROOT."
  (require 'org-src)
  (pcase-let ((`(,file ,lines ,rev ,code ,lang) anchor))
    (make-directory (file-name-directory review) t)
    (ereslibre/review-prune (file-name-directory review))
    (with-temp-buffer
      (unless (file-exists-p review)
        (insert (format "#+title: Review of %s\n#+worktree: %s\n#+todo: TODO QUESTION | DONE\n\n"
                        (file-name-nondirectory (directory-file-name root))
                        root)))
      (insert (format "* TODO %s\n:PROPERTIES:\n" (ereslibre/review--title file lines)))
      (when file
        (insert (format ":FILE: %s\n" file)))
      (when lines
        (insert (format ":LINES: %d-%d\n" (car lines) (cdr lines))))
      (insert (format ":REVISION: %s\n:END:\n" rev))
      (when code
        (insert (format "#+begin_src %s\n%s\n#+end_src\n"
                        lang
                        (string-trim-right (org-escape-code-in-string code) "\n+"))))
      ;; A line starting with stars would open a new entry.
      (insert "\n" (replace-regexp-in-string "^\\*+ " "- " note) "\n\n")
      (write-region nil nil review t 'silent))
    (when-let* ((buffer (get-file-buffer review)))
      (with-current-buffer buffer (revert-buffer t t t)))
    (let ((default-directory root))
      (magit-refresh))
    (message "%d open review comment(s); run /address-review in the agent"
             (length (ereslibre/review--entries review)))))

;;; Looking at and disposing of them

(defun ereslibre/review-open ()
  "Visit this worktree's review comments."
  (interactive)
  (let ((review (ereslibre/review-file)))
    (unless (file-exists-p review)
      (user-error "No review comments for this worktree"))
    (find-file-other-window review)
    ;; The agent edits the file too.
    (auto-revert-mode 1)))

(defun ereslibre/review-discard ()
  "Delete this worktree's review comments."
  (interactive)
  (let ((review (ereslibre/review-file)))
    (unless (file-exists-p review)
      (user-error "No review comments for this worktree"))
    (when (yes-or-no-p "Discard this worktree's review comments? ")
      (delete-file review)
      (magit-refresh)
      (when-let* ((buffer (get-file-buffer review)))
        (kill-buffer buffer)))))

(defun ereslibre/review-prune (dir)
  "Delete the review files in DIR whose worktree no longer exists."
  (dolist (review (directory-files dir t "\\.org\\'"))
    (with-temp-buffer
      (insert-file-contents review nil 0 4096)
      (when (and (re-search-forward "^#\\+worktree: \\(.+\\)$" nil t)
                 (not (file-directory-p (match-string 1))))
        (delete-file review)))))

;;; Status buffer

(defvar-keymap magit-agent-review-section-map
  :doc "Keymap for the review comments section."
  "<remap> <magit-visit-thing>" #'ereslibre/review-open
  "<remap> <magit-delete-thing>" #'ereslibre/review-discard)

(defun ereslibre/review-insert-status ()
  "Insert this worktree's open review comments into the status buffer."
  (when-let* ((root (magit-toplevel))
              (entries (ignore-errors
                         (ereslibre/review--entries (ereslibre/review-file root)))))
    (magit-insert-section (agent-review)
      (magit-insert-heading (format "Review comments (%d)" (length entries)))
      (dolist (entry entries)
        (insert (propertize (car entry) 'font-lock-face
                            (if (equal (car entry) "QUESTION") 'warning 'shadow))
                " " (cdr entry) "\n"))
      (insert "\n"))))

(magit-add-section-hook 'magit-status-sections-hook
                        #'ereslibre/review-insert-status
                        'magit-insert-untracked-files)

(global-set-key (kbd "C-c m w n") #'ereslibre/review-comment)
(global-set-key (kbd "C-c m w o") #'ereslibre/review-open)
(global-set-key (kbd "C-c m w k") #'ereslibre/review-discard)

;;; agent-review.el ends here
