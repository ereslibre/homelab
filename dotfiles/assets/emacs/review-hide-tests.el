;;; review-hide-tests.el --- Collapse tests in magit diffs -*- lexical-binding: t -*-

;; Reviewing a change for what it does, with the tests out of the way: in a
;; magit buffer with `ereslibre/review-hide-tests-mode' on, test files and the
;; hunks that only touch tests start collapsed. Their headings stay, so
;; nothing changes unnoticed, and TAB still opens any of them.
;;
;; A file is a test as a whole when its path matches one of
;; `ereslibre/review-test-file-regexps'. Tests that live next to the code
;; (Rust's `#[cfg(test)]' modules and `#[test]' functions) are found with
;; tree-sitter, on both sides of the diff: a hunk is a test when every
;; non-blank line it adds or removes is inside one. A file whose hunks are all
;; tests is collapsed as a whole.

(require 'magit)
(require 'treesit)

(defvar ereslibre/review-test-file-regexps
  (list (rx (or bos "/") (or "test" "tests" "__tests__" "testdata" "spec") "/")
        (rx "_test." (+ (not (any "/."))) eos)          ; Go, Python, Elixir, ...
        (rx (or bos "/") "test_" (* (not "/")) ".py" eos)
        (rx (or bos "/") "conftest.py" eos)
        (rx "." (or "test" "spec") "." (+ (not (any "/."))) eos) ; foo.test.ts
        (rx "_spec.rb" eos)
        (rx "Test" (? "s") "." (or "java" "kt" "cs" "swift") eos))
  "Paths, relative to the repository, of files that are tests as a whole.")

(defvar ereslibre/review-test-ranges-functions
  '(("\\.rs\\'" . ereslibre/review--rust-test-ranges))
  "Alist of (REGEXP . FUNCTION) finding the tests inside a file.
FUNCTION is called in a buffer holding a file whose path matches
REGEXP, and returns the tests in it as a list of (FIRST . LAST) line
ranges.")

(defconst ereslibre/review--rust-test-attribute
  (rx bos "#[" (* space)
      (or (seq "cfg" (* space) "(" (* space) "test" (* space) ")")
          (seq (* (+ (any "a-z0-9_")) "::")
               (or "test" "rstest" "test_case" "quickcheck")
               symbol-end)))
  "An attribute that makes the Rust item it is on a test.")

(defun ereslibre/review--rust-test-ranges ()
  "Return the line ranges of the tests in this buffer of Rust code.
A test is an item (a module, a function...) with a test attribute,
along with the attributes and comments right above it."
  (when (treesit-ready-p 'rust t)
    (let ((root (treesit-parser-root-node (treesit-parser-create 'rust)))
          (decoration '("attribute_item" "line_comment" "block_comment"))
          ranges)
      (dolist (capture (treesit-query-capture root '((attribute_item) @attribute)))
        (let ((attribute (cdr capture)))
          (when (string-match-p ereslibre/review--rust-test-attribute
                                (treesit-node-text attribute t))
            (let ((first attribute)
                  (item (treesit-node-next-sibling attribute)))
              (while (and item (member (treesit-node-type item) decoration))
                (setq item (treesit-node-next-sibling item)))
              (while (and (treesit-node-prev-sibling first)
                          (member (treesit-node-type (treesit-node-prev-sibling first))
                                  decoration))
                (setq first (treesit-node-prev-sibling first)))
              (when item
                (push (cons (line-number-at-pos (treesit-node-start first))
                            (line-number-at-pos (treesit-node-end item)))
                      ranges))))))
      ranges)))

(define-minor-mode ereslibre/review-hide-tests-mode
  "Collapse test files, and hunks that only touch tests, in this magit buffer.
Turning it on or off lays the files and hunks out again: those expanded
or collapsed by hand go back to how they start."
  :lighter " -tests"
  (unless (derived-mode-p 'magit-mode)
    (setq ereslibre/review-hide-tests-mode nil)
    (user-error "Not in a magit buffer"))
  ;; A refresh keeps what the cache says, and nothing else (sections are
  ;; not inherited from the previous refresh, see `magit-insert-section'):
  ;; forget the files and hunks, and they start over.
  (setq magit-section-visibility-cache
        (seq-remove (lambda (entry) (memq (car-safe (car-safe (car entry))) '(file hunk)))
                    magit-section-visibility-cache))
  (magit-refresh-buffer))

(defvar ereslibre/review-hide-tests-next nil
  "When non-nil, the next magit diff buffer set up starts hiding tests.
Bind it around a command like `magit-diff-range'.")

(defun ereslibre/review--hide-tests-next ()
  "Start hiding tests if `ereslibre/review-hide-tests-next' says so.
Only the variable is set: the buffer is about to be refreshed anyway."
  (when ereslibre/review-hide-tests-next
    (setq ereslibre/review-hide-tests-mode t)))
(add-hook 'magit-diff-mode-hook #'ereslibre/review--hide-tests-next)

(defun ereslibre/review-hide-tests-in (buffer hide)
  "Make magit BUFFER hide its tests when HIDE is non-nil, show them otherwise."
  (with-current-buffer buffer
    (unless (eq (not hide) (not ereslibre/review-hide-tests-mode))
      (ereslibre/review-hide-tests-mode (if hide 1 -1)))))

;;; Telling tests apart

(defvar-local ereslibre/review--test-hunks nil
  "Hunk sections found to be tests during the current refresh.")

(defvar-local ereslibre/review--test-ranges-cache nil
  "(REFRESH-START . TABLE): the tests found per side and file in a refresh.")

(defun ereslibre/review--test-file-p (file)
  "Return non-nil if FILE, relative to the repository, is a test as a whole."
  (and file (seq-some (lambda (regexp) (string-match-p regexp file))
                      ereslibre/review-test-file-regexps)))

(defun ereslibre/review--test-ranges-function (file)
  (and file (cdr (seq-find (lambda (entry) (string-match-p (car entry) file))
                           ereslibre/review-test-ranges-functions))))

(defun ereslibre/review--diff-sides (file-section)
  "Return (OLD . NEW): what the two sides of FILE-SECTION's diff are.
Each is a revision, `:index' or `:worktree'; nil when not known."
  (cond
   ((derived-mode-p 'magit-revision-mode)
    (cons (concat magit-buffer-revision "^") magit-buffer-revision))
   ((derived-mode-p 'magit-diff-mode)
    (pcase magit-buffer-diff-type
      ('committed
       (let ((range magit-buffer-diff-range))
         (if (nth 2 (magit--split-range-raw range))
             (magit-split-range range)
           (cons range (if (equal magit-buffer-diff-typearg "--cached")
                           :index
                         :worktree)))))
      ('staged (cons "HEAD" :index))
      ('unstaged (cons :index :worktree))))
   (t
    (pcase (and (oref file-section parent) (oref (oref file-section parent) type))
      ('staged (cons "HEAD" :index))
      ('unstaged (cons :index :worktree))))))

(defun ereslibre/review--test-ranges (side file)
  "Return the line ranges of the tests in FILE as of SIDE of the diff."
  (when-let* ((side side)
              (fn (ereslibre/review--test-ranges-function file)))
    (unless (and magit--refresh-start-time
                 (equal (car ereslibre/review--test-ranges-cache) magit--refresh-start-time))
      (setq ereslibre/review--test-ranges-cache
            (cons magit--refresh-start-time (make-hash-table :test #'equal))))
    (let ((table (cdr ereslibre/review--test-ranges-cache))
          (key (cons side file)))
      (if-let* ((cached (gethash key table)))
          (car cached)
        (let ((ranges
               (with-temp-buffer
                 (pcase side
                   (:worktree (let ((path (expand-file-name file (magit-toplevel))))
                                (when (file-regular-p path)
                                  (insert-file-contents path))))
                   (:index (magit-git-insert "show" (concat ":" file)))
                   (_ (magit-git-insert "show" (concat side ":" file))))
                 (and (> (buffer-size) 0) (funcall fn)))))
          (puthash key (list ranges) table)
          ranges)))))

(defun ereslibre/review--test-hunk-p (hunk)
  "Return non-nil if HUNK, whose diff text follows point, only touches tests."
  (let ((file (oref hunk parent)))
    (and (not (oref hunk combined))
         file (eq (oref file type) 'file)
         ;; Inside a test file every hunk is a test: when the file is
         ;; opened, show them.
         (not (ereslibre/review--test-file-p (oref file value)))
         (ereslibre/review--test-ranges-function (oref file value))
         (pcase-let* ((`(,old . ,new) (ereslibre/review--diff-sides file))
                      (old-ranges (ereslibre/review--test-ranges
                                   old (or (oref file source) (oref file value))))
                      (new-ranges (ereslibre/review--test-ranges new (oref file value)))
                      (old-line (car (oref hunk from-range)))
                      (new-line (car (oref hunk to-range)))
                      (inside (lambda (line ranges)
                                (seq-some (lambda (range)
                                            (<= (car range) line (cdr range)))
                                          ranges)))
                      (seen nil)
                      (ok (or old-ranges new-ranges)))
           (save-excursion
             (forward-line)
             (while (and ok (not (eobp)) (looking-at "^[-+ \\]"))
               (let ((blank (looking-at "^.[ \t]*$")))
                 (pcase (char-after)
                   (?\s (setq old-line (1+ old-line)
                              new-line (1+ new-line)))
                   (?- (unless blank
                         (if (funcall inside old-line old-ranges)
                             (setq seen t)
                           (setq ok nil)))
                       (setq old-line (1+ old-line)))
                   (?+ (unless blank
                         (if (funcall inside new-line new-ranges)
                             (setq seen t)
                           (setq ok nil)))
                       (setq new-line (1+ new-line)))))
               (forward-line)))
           (and ok seen)))))

(defun ereslibre/review--test-visibility (section)
  "Start SECTION collapsed if it is a test, and tests are being hidden.
Runs after `magit-section-cached-visibility', so a section expanded by
hand stays expanded."
  (when ereslibre/review-hide-tests-mode
    (pcase (oref section type)
      ('file (and (ereslibre/review--test-file-p (oref section value)) 'hide))
      ('hunk (when (ereslibre/review--test-hunk-p section)
               (push section ereslibre/review--test-hunks)
               'hide)))))
(add-hook 'magit-section-set-visibility-hook #'ereslibre/review--test-visibility t)

(defun ereslibre/review--collapse-test-only-file ()
  "Collapse the file section just inserted when all its hunks are tests."
  (when-let* ((_ ereslibre/review-hide-tests-mode)
              (section magit-insert-section--current)
              (_ (eq (oref section type) 'file))
              (hunks (oref section children))
              (_ (not (magit-section-cached-visibility section))))
    (when (seq-every-p (lambda (hunk) (memq hunk ereslibre/review--test-hunks)) hunks)
      (oset section hidden t))
    (setq ereslibre/review--test-hunks
          (seq-difference ereslibre/review--test-hunks hunks #'eq))))
(add-hook 'magit-insert-section-hook #'ereslibre/review--collapse-test-only-file)

(global-set-key (kbd "C-c m w h") #'ereslibre/review-hide-tests-mode)

;;; review-hide-tests.el ends here
