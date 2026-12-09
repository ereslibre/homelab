;;; agent-review.el --- Review comments for coding agents -*- lexical-binding: t -*-

;; Reviewing an agent's worktree from magit: a comment taken on a line, a
;; region, a hunk, a file or the change as a whole lands in an org file that
;; belongs to the worktree but lives outside it (see agent-review-file.nix).
;; The agent's `address-review' skill works through that file, deleting each
;; entry it resolves and the file itself once none are left. Entries it could
;; not settle come back as QUESTION, and show up in the status buffer.
;;
;; Open comments are shown where they belong: in magit diffs and in file and
;; blob buffers the lines a comment is about are highlighted, with the comment
;; in a box below them, and the status buffer lists them all. They follow the
;; review file, so they go away as the agent resolves them.
;;
;; The file is disposable: besides the agent deleting it, files whose worktree
;; is gone are pruned here, and `ereslibre/review-discard' drops one by hand.

(require 'magit)
(require 'filenotify)

(defvar envrc-global-modes)

(defface ereslibre/review-marker '((t :inherit warning))
  "Face for the bar and the heading of a review comment shown in a buffer.")

(defface ereslibre/review-note '((t :inherit font-lock-doc-face))
  "Face for the text of a review comment shown in a buffer.")

(defface ereslibre/review-box '((t :inherit default :extend t))
  "Face under a review comment shown in a buffer.
It keeps the faces of the text around the comment out of it.")

(defface ereslibre/review-line '((t :inherit secondary-selection :extend t))
  "Face for the lines a review comment is about.")

(defface ereslibre/review-target '((t :inherit region :extend t))
  "Face for what the review comment being written is about.")

(defvar ereslibre/review-show-comments t
  "Whether buffers show the review comments about what they display.")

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
        (let ((review (let ((default-directory root))
                        (car (process-lines ereslibre/review-file-command)))))
          (ereslibre/review--watch (file-name-directory review))
          (puthash root review ereslibre/review--files)))))

(defun ereslibre/review--entries (review)
  "Return the open entries of file REVIEW as plists.
Each has :state, :title and :note, the :beg and :end positions of the
entry in REVIEW and, as far as the entry has them, :file, :lines (a
\(FIRST . LAST) pair), :revision, :code and :lang."
  (when (file-exists-p review)
    (require 'org-src)
    (with-temp-buffer
      (insert-file-contents review)
      (let ((case-fold-search nil)
            entries)
        (while (re-search-forward "^\\* \\(TODO\\|QUESTION\\) \\(.*\\)$" nil t)
          (let* ((entry (list :state (match-string 1)
                              :title (match-string 2)
                              :beg (match-beginning 0)))
                 (end (save-excursion
                        (if (re-search-forward "^\\* " nil t)
                            (match-beginning 0)
                          (point-max))))
                 (drawer (save-excursion
                           (and (re-search-forward "^:END:\n" end t) (point))))
                 (property (lambda (name)
                             (save-excursion
                               (and drawer
                                    (re-search-forward (format "^:%s: \\(.*\\)$" name)
                                                       drawer t)
                                    (match-string 1))))))
            (forward-line 1)
            (when-let* ((file (funcall property "FILE")))
              (setq entry (plist-put entry :file file)))
            (when-let* ((lines (funcall property "LINES"))
                        ((string-match "\\`\\([0-9]+\\)-\\([0-9]+\\)\\'" lines)))
              (setq entry (plist-put entry :lines
                                     (cons (string-to-number (match-string 1 lines))
                                           (string-to-number (match-string 2 lines))))))
            (when-let* ((rev (funcall property "REVISION")))
              (setq entry (plist-put entry :revision rev)))
            (when drawer
              (goto-char drawer))
            (when (looking-at "#\\+begin_src \\(.*\\)\n")
              (let ((lang (match-string 1))
                    (code (match-end 0)))
                (when (re-search-forward "^#\\+end_src\n?" end t)
                  (setq entry (plist-put entry :lang lang))
                  (setq entry (plist-put entry :code
                                         (org-unescape-code-in-string
                                          (buffer-substring-no-properties
                                           code (max code (1- (match-beginning 0))))))))))
            (setq entry (plist-put entry :note
                                   (string-trim (buffer-substring-no-properties
                                                 (min (point) end) end))))
            (push (plist-put entry :end end) entries)
            (goto-char end)))
        (nreverse entries)))))

(defun ereslibre/review--same-p (a b)
  "Whether entries A and B are the same comment."
  (and (equal (plist-get a :title) (plist-get b :title))
       (equal (plist-get a :code) (plist-get b :code))
       (equal (plist-get a :note) (plist-get b :note))))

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

(defun ereslibre/review--target-span (anchor)
  "Return the (BEG . END) positions in this buffer that ANCHOR stands for.
That is what to point out while a comment on it is being written: the
lines, the hunk or, for a whole file in a magit buffer, its heading."
  (pcase-let ((`(,beg . ,end) (ereslibre/review--span))
              (`(,file ,lines) anchor))
    (cond ((not file) nil)
          ((derived-mode-p 'magit-mode)
           (let ((section (save-excursion (goto-char beg) (magit-current-section))))
             (cond ((not lines)
                    (while (and section (not (magit-section-match 'file section)))
                      (setq section (oref section parent)))
                    (and section
                         (cons (oref section start)
                               (or (oref section content) (oref section end)))))
                   ((and (not (use-region-p))
                         (magit-section-match 'hunk section)
                         (< (point) (oref section content)))
                    (cons (oref section start) (oref section end)))
                   (t (cons beg (min (1+ end) (point-max)))))))
          ((derived-mode-p 'dired-mode)
           (cons (line-beginning-position) (min (1+ (line-end-position)) (point-max))))
          (lines (cons beg (min (1+ end) (point-max)))))))

(defun ereslibre/review--title (file lines)
  "Return the title of an entry about LINES of FILE."
  (cond ((not file) "General")
        ((not lines) file)
        ((= (car lines) (cdr lines)) (format "%s:%d" file (car lines)))
        (t (format "%s:%d-%d" file (car lines) (cdr lines)))))

;;; Writing comments

(defvar-local ereslibre/review--target nil
  "The (REVIEW ROOT ANCHOR) the comment being composed is for.")

(defvar-local ereslibre/review--target-overlay nil
  "The overlay pointing out what the comment being composed is about.")

(defun ereslibre/review--drop-target-overlay ()
  "Stop pointing out what the comment being composed is about."
  (when (overlayp ereslibre/review--target-overlay)
    (delete-overlay ereslibre/review--target-overlay)))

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
         (target (list (ereslibre/review-file root) root anchor))
         ;; The region goes away below: keep what it covered in sight for as
         ;; long as the comment is being written.
         (span (ereslibre/review--target-span anchor))
         (overlay (and span (make-overlay (car span) (cdr span)))))
    (when overlay
      (overlay-put overlay 'face 'ereslibre/review-target)
      (overlay-put overlay 'priority 100)
      (overlay-put overlay 'evaporate t))
    (deactivate-mark)
    (pop-to-buffer (generate-new-buffer "*review comment*")
                   '(display-buffer-below-selected (window-height . 10)))
    ;; Nothing here needs the worktree's direnv environment.
    (let ((envrc-global-modes nil))
      (org-mode))
    (ereslibre/review-compose-mode 1)
    (add-hook 'kill-buffer-hook #'ereslibre/review--drop-target-overlay nil t)
    (setq ereslibre/review--target target
          ereslibre/review--target-overlay overlay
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
    (ereslibre/review--refresh root)
    (message "%d open review comment(s); run /address-review in the agent"
             (length (ereslibre/review--entries review)))))

;;; Showing them where they belong

(defvar-local ereslibre/review--root nil
  "The worktree of the file this buffer shows, once it has been asked for.")
(put 'ereslibre/review--root 'permanent-local t)

(defun ereslibre/review--new-side (entry)
  "Return the text ENTRY is about as it reads in the file, or nil.
For an excerpt of a diff those are its lines without the removed ones."
  (when-let* ((code (plist-get entry :code)))
    (let ((text (if (not (equal (plist-get entry :lang) "diff"))
                    code
                  (mapconcat (lambda (line) (substring line (min 1 (length line))))
                             (seq-remove (lambda (line)
                                           (string-match-p "\\`\\(@@\\|-\\|\\\\\\)" line))
                                         (split-string code "\n"))
                             "\n"))))
      (and (string-match-p "[^ \t\n]" text) text))))

(defun ereslibre/review--search-lines (text bound)
  "Return the (BEG . END) of each occurrence of TEXT as whole lines.
The search runs from point to BOUND."
  (let (found)
    (while (search-forward text bound t)
      (let ((beg (match-beginning 0)))
        (when (and (eolp) (save-excursion (goto-char beg) (bolp)))
          (push (cons beg (point)) found))
        (goto-char (min (1+ beg) (point-max)))))
    (nreverse found)))

(defun ereslibre/review--locate-in-file (entry)
  "Return the (BEG . END) positions ENTRY is about in this file buffer.
The excerpt decides, wherever it is closest to the entry's line numbers;
those decide alone if the excerpt is nowhere to be found. Return nil if
the lines no longer exist. An entry on the whole file is at the top."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (pcase-let ((`(,first . ,last) (plist-get entry :lines)))
        (if (not first)
            (cons (point-min) (point-min))
          (let* ((there (zerop (forward-line (1- first))))
                 (want (point))
                 (text (ereslibre/review--new-side entry))
                 best)
            (when text
              (goto-char (point-min))
              (dolist (span (ereslibre/review--search-lines text nil))
                (when (or (not best)
                          (< (abs (- (car span) want)) (abs (- (car best) want))))
                  (setq best span))))
            (or best
                (and there
                     (progn (goto-char want) (not (eobp)))
                     (zerop (forward-line (- last first)))
                     (cons want (line-end-position))))))))))

(defun ereslibre/review--locate-in-section (entry section)
  "Return the (BEG . END) positions ENTRY is about in file SECTION, or nil.
SECTION is the diff of the entry's file in a magit buffer."
  (pcase-let ((`(,first . ,last) (plist-get entry :lines))
              (code (plist-get entry :code)))
    (cond
     ;; The whole file: its heading.
     ((not first)
      (cons (oref section start) (oref section start)))
     ;; The very lines the comment was taken on.
     ((and code (equal (plist-get entry :lang) "diff")
           (save-excursion
             (goto-char (oref section start))
             (car (ereslibre/review--search-lines code (oref section end))))))
     ;; Another diff of the file, or a comment taken in the file itself: the
     ;; lines with those numbers on the new side.
     (t
      (let (beg end)
        (dolist (hunk (oref section children))
          (when-let* (((magit-section-match 'hunk hunk))
                      (line (car-safe (oref hunk to-range)))
                      ((numberp line))
                      (content (oref hunk content)))
            (save-excursion
              (goto-char content)
              (while (< (point) (oref hunk end))
                (unless (memq (char-after) '(?- ?\\))
                  (when (<= first line last)
                    (unless beg (setq beg (point)))
                    (setq end (line-end-position)))
                  (setq line (1+ line)))
                (forward-line 1)))))
        (and beg (cons beg end)))))))

(defun ereslibre/review--box (entry)
  "Return the lines showing ENTRY in a buffer."
  (let* ((bar (propertize "┃ " 'face 'ereslibre/review-marker))
         (state (plist-get entry :state))
         (heading (concat (propertize state 'face (if (equal state "QUESTION")
                                                      '(bold error)
                                                    '(bold ereslibre/review-marker)))
                          " "
                          (propertize (plist-get entry :title) 'face 'bold)
                          (and (plist-get entry :revision)
                               (propertize (concat "  " (plist-get entry :revision))
                                           'face 'shadow))))
         (note (mapcar (lambda (line) (propertize line 'face 'ereslibre/review-note))
                       (split-string (plist-get entry :note) "\n")))
         (box (mapconcat (lambda (line) (concat bar line "\n")) (cons heading note))))
    (add-face-text-property 0 (length box) 'ereslibre/review-box t box)
    box))

(defun ereslibre/review--mark (beg end entry &optional above)
  "Show ENTRY on the lines from BEG to END.
The comment goes below them, or with ABOVE over them."
  (let* ((eol (save-excursion (goto-char end) (line-end-position)))
         ;; Up to the start of the next line: a box hanging off the end of
         ;; the last one would take the cursor with it.
         (end (min (1+ eol) (point-max)))
         (overlay (make-overlay beg end nil t))
         (box (ereslibre/review--box entry)))
    (overlay-put overlay 'ereslibre/review t)
    (overlay-put overlay 'ereslibre/review-entry entry)
    (overlay-put overlay 'evaporate (< beg end))
    (cond (above (overlay-put overlay 'before-string box))
          ((> end eol) (overlay-put overlay 'after-string box))
          ;; The last line of a buffer that does not end in a newline.
          (t (overlay-put overlay 'after-string
                          (concat "\n" (string-trim-right box "\n")))))
    (when (plist-get entry :lines)
      (overlay-put overlay 'face 'ereslibre/review-line)
      (when (display-graphic-p)
        (save-excursion
          (goto-char beg)
          (while (and (<= (point) eol) (not (eobp)))
            (let ((mark (make-overlay (point) (min (point-max) (1+ (line-end-position))))))
              (overlay-put mark 'ereslibre/review t)
              (overlay-put mark 'evaporate t)
              (overlay-put mark 'before-string
                           (propertize "|" 'display
                                       '(left-fringe vertical-bar ereslibre/review-marker))))
            (forward-line 1)))))))

(defun ereslibre/review--file-sections (section)
  "Return the diffs of files at or below SECTION."
  (cond ((magit-section-match 'diffstat section) nil)
        ((magit-section-match 'file section) (list section))
        (t (mapcan #'ereslibre/review--file-sections (oref section children)))))

(defun ereslibre/review-decorate ()
  "Show the review comments about what this buffer displays.
That is a magit buffer with diffs in it, or a file or a blob of one."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'ereslibre/review t))
  (when-let* ((ereslibre/review-show-comments)
              (magit (if (derived-mode-p 'magit-mode) 'magit 'file))
              (root (if (eq magit 'magit)
                        (and magit-root-section (magit-toplevel))
                      ereslibre/review--root))
              (entries (ignore-errors
                         (ereslibre/review--entries (ereslibre/review-file root)))))
    (if (eq magit 'magit)
        (dolist (section (ereslibre/review--file-sections magit-root-section))
          (dolist (entry entries)
            (when-let* (((equal (plist-get entry :file) (oref section value)))
                        (span (ereslibre/review--locate-in-section entry section)))
              (ereslibre/review--mark (car span) (cdr span) entry))))
      (when-let* ((name (magit-file-relative-name)))
        (dolist (entry entries)
          (when-let* (((equal (plist-get entry :file) name))
                      (span (ereslibre/review--locate-in-file entry)))
            (ereslibre/review--mark (car span) (cdr span) entry
                                    (not (plist-get entry :lines)))))))))

(defun ereslibre/review--setup-file ()
  "Show the review comments about the file or blob this buffer visits."
  (unless (file-remote-p default-directory)
    (setq ereslibre/review--root (ignore-errors (magit-toplevel)))
    (ereslibre/review-decorate)))

(add-hook 'magit-refresh-buffer-hook #'ereslibre/review-decorate)
(add-hook 'find-file-hook #'ereslibre/review--setup-file)
(add-hook 'magit-find-blob-hook #'ereslibre/review--setup-file t)
(add-hook 'after-revert-hook #'ereslibre/review-decorate)

;;; Keeping up with the review file

(defvar ereslibre/review--seen (make-hash-table :test #'equal)
  "What each worktree's review file looked like when it was last shown.")

(defvar ereslibre/review--watched nil
  "Whether the directory the review files live in is being watched.")

(defvar ereslibre/review--pending nil
  "Worktrees whose review file changed and has not been looked at yet.")

(defun ereslibre/review--refresh (&optional root changed)
  "Show the review comments of worktree ROOT anew, or of all of them.
With CHANGED, only if its review file is not as it was last shown."
  (let* ((review (and root (ereslibre/review-file root)))
         (state (and review
                     (when-let* ((attributes (file-attributes review)))
                       (cons (file-attribute-modification-time attributes)
                             (file-attribute-size attributes))))))
    (unless (and changed (equal state (gethash root ereslibre/review--seen 'never)))
      (when root
        (puthash root state ereslibre/review--seen))
      (when-let* ((review)
                  (buffer (get-file-buffer review))
                  ((not (buffer-modified-p buffer))))
        (with-current-buffer buffer
          (if (file-exists-p review)
              (revert-buffer t t t)
            (kill-buffer))))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (cond ((not (derived-mode-p 'magit-mode))
                 (when (and ereslibre/review--root
                            (or (not root) (equal root ereslibre/review--root)))
                   (ereslibre/review-decorate)))
                ((and root (not (equal root (expand-file-name default-directory)))))
                ;; The status buffer lists them as well.
                ((and root (derived-mode-p 'magit-status-mode))
                 (magit-refresh-buffer))
                (t
                 (ereslibre/review-decorate))))))))

(defun ereslibre/review--watch (dir)
  "Follow the changes agents make to the review files in DIR."
  (unless ereslibre/review--watched
    (make-directory dir t)
    (setq ereslibre/review--watched
          (ignore-errors
            (file-notify-add-watch dir '(change) #'ereslibre/review--notice)))))

(defun ereslibre/review--notice (event)
  "Take note of file notification EVENT about a review file."
  (maphash (lambda (root review)
             (when (member review (cddr event))
               (unless ereslibre/review--pending
                 (run-with-timer 0.5 nil #'ereslibre/review--catch-up))
               (cl-pushnew root ereslibre/review--pending :test #'equal)))
           ereslibre/review--files))

(defun ereslibre/review--catch-up ()
  "Show the review comments of the worktrees whose review file changed."
  (let ((roots ereslibre/review--pending))
    (setq ereslibre/review--pending nil)
    (dolist (root roots)
      (when (file-directory-p root)
        (with-demoted-errors "Review comments: %S"
          (ereslibre/review--refresh root t))))))

;;; Looking at and disposing of them

(defun ereslibre/review--at-point ()
  "Return the review comment point is on, if any."
  (or (and (derived-mode-p 'magit-mode)
           (when-let* ((section (magit-current-section))
                       ((magit-section-match 'agent-review-entry section)))
             (oref section value)))
      (seq-some (lambda (overlay) (overlay-get overlay 'ereslibre/review-entry))
                (overlays-in (line-beginning-position)
                             (min (point-max) (1+ (line-end-position)))))))

(defun ereslibre/review-open ()
  "Visit this worktree's review comments, at the one point is on if any."
  (interactive)
  (let ((review (ereslibre/review-file))
        (entry (ereslibre/review--at-point)))
    (unless (file-exists-p review)
      (user-error "No review comments for this worktree"))
    (find-file-other-window review)
    ;; The agent edits the file too.
    (auto-revert-mode 1)
    (when-let* ((entry)
                (current (seq-find (lambda (other) (ereslibre/review--same-p entry other))
                                   (ereslibre/review--entries review))))
      (widen)
      (goto-char (min (plist-get current :beg) (point-max)))
      (when (fboundp 'org-fold-show-entry)
        (org-fold-show-entry)))))

(defun ereslibre/review-visit ()
  "Visit the code the review comment at point is about.
Without one, or for one on the change as a whole, visit the review file."
  (interactive)
  (let* ((entry (ereslibre/review--at-point))
         (file (and entry (plist-get entry :file)
                    (expand-file-name (plist-get entry :file) (ereslibre/review-root)))))
    (cond ((not file)
           (ereslibre/review-open))
          ((not (file-exists-p file))
           (user-error "%s no longer exists" (plist-get entry :file)))
          (t
           (find-file-other-window file)
           (when-let* (((not (derived-mode-p 'dired-mode)))
                       (span (ereslibre/review--locate-in-file entry)))
             (push-mark)
             (goto-char (car span)))))))

(defun ereslibre/review-next-comment (&optional backward)
  "Move to the next review comment shown in this buffer.
With BACKWARD, move to the previous one."
  (interactive)
  (let* ((starts (sort (delete-dups
                        (mapcar #'overlay-start
                                (seq-filter (lambda (overlay)
                                              (overlay-get overlay 'ereslibre/review-entry))
                                            (overlays-in (point-min) (point-max)))))
                       #'<))
         (target (if backward
                     (car (last (seq-filter (lambda (start) (< start (point))) starts)))
                   (seq-find (lambda (start) (> start (point))) starts))))
    (unless target
      (user-error "No %s review comment in this buffer" (if backward "previous" "next")))
    (goto-char target)
    (when (derived-mode-p 'magit-mode)
      (let ((section (magit-current-section)))
        (while section
          (when (oref section hidden)
            (magit-section-show section))
          (setq section (oref section parent)))))))

(defun ereslibre/review-previous-comment ()
  "Move to the previous review comment shown in this buffer."
  (interactive)
  (ereslibre/review-next-comment t))

(defun ereslibre/review-toggle-comments ()
  "Show or hide review comments in the buffers they are about."
  (interactive)
  (setq ereslibre/review-show-comments (not ereslibre/review-show-comments))
  (ereslibre/review--refresh)
  (message "Review comments %s" (if ereslibre/review-show-comments "shown" "hidden")))

(defun ereslibre/review-delete-comment ()
  "Delete the review comment point is on."
  (interactive)
  (let* ((entry (or (ereslibre/review--at-point)
                    (user-error "No review comment here")))
         (root (ereslibre/review-root))
         (review (ereslibre/review-file root))
         (entries (ereslibre/review--entries review))
         (current (or (seq-find (lambda (other) (ereslibre/review--same-p entry other))
                                entries)
                      (user-error "That comment is already gone"))))
    (when (y-or-n-p (format "Delete the comment on %s? " (plist-get entry :title)))
      (when-let* ((buffer (get-file-buffer review))
                  ((buffer-modified-p buffer)))
        (user-error "Save or revert %s first" (buffer-name buffer)))
      (if (not (cdr entries))
          (delete-file review)
        (with-temp-buffer
          (insert-file-contents review)
          (delete-region (plist-get current :beg) (plist-get current :end))
          (write-region nil nil review nil 'silent)))
      (ereslibre/review--refresh root))))

(defun ereslibre/review-discard ()
  "Delete this worktree's review comments."
  (interactive)
  (let* ((root (ereslibre/review-root))
         (review (ereslibre/review-file root)))
    (unless (file-exists-p review)
      (user-error "No review comments for this worktree"))
    (when (yes-or-no-p "Discard this worktree's review comments? ")
      (delete-file review)
      (when-let* ((buffer (get-file-buffer review)))
        (kill-buffer buffer))
      (ereslibre/review--refresh root))))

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

(defvar-keymap magit-agent-review-entry-section-map
  :doc "Keymap for a comment in the review comments section."
  "<remap> <magit-visit-thing>" #'ereslibre/review-visit
  "<remap> <magit-delete-thing>" #'ereslibre/review-delete-comment)

(defun ereslibre/review-insert-status ()
  "Insert this worktree's open review comments into the status buffer.
Each is a section of its own, with the comment folded away under it."
  (when-let* ((root (magit-toplevel))
              (entries (ignore-errors
                         (ereslibre/review--entries (ereslibre/review-file root)))))
    (magit-insert-section (agent-review)
      (magit-insert-heading (format "Review comments (%d)" (length entries)))
      (dolist (entry entries)
        (let ((state (plist-get entry :state))
              (note (split-string (plist-get entry :note) "\n")))
          (magit-insert-section (agent-review-entry entry t)
            (magit-insert-heading
              (concat (propertize state 'font-lock-face
                                  (if (equal state "QUESTION") 'warning 'shadow))
                      " " (plist-get entry :title) "  "
                      (propertize (truncate-string-to-width (car note) 60 nil nil t)
                                  'font-lock-face 'ereslibre/review-note)))
            (dolist (line note)
              (insert "  " (propertize line 'font-lock-face 'ereslibre/review-note) "\n")))))
      (insert "\n"))))

(magit-add-section-hook 'magit-status-sections-hook
                        #'ereslibre/review-insert-status
                        'magit-insert-untracked-files)

(global-set-key (kbd "C-c m w n") #'ereslibre/review-comment)
(global-set-key (kbd "C-c m w o") #'ereslibre/review-open)
(global-set-key (kbd "C-c m w k") #'ereslibre/review-discard)
(global-set-key (kbd "C-c m w x") #'ereslibre/review-delete-comment)
(global-set-key (kbd "C-c m w ]") #'ereslibre/review-next-comment)
(global-set-key (kbd "C-c m w [") #'ereslibre/review-previous-comment)
(global-set-key (kbd "C-c m w t") #'ereslibre/review-toggle-comments)

;;; agent-review.el ends here
