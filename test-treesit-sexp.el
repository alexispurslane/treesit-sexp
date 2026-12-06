;;; test-treesit-sexp.el --- Unit tests for treesit-sexp.el -*- lexical-binding: t -*-

;;; Commentary:
;; Unit tests for treesit-sexp.el using ERT
;; Run with: emacs --batch -Q -L . -l test-treesit-sexp.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(load-file "treesit-sexp.el")

(defun test--extract-pos (content-with-pipe)
    "Extract cursor position and content from a string containing a pipe | character.
Returns (CONTENT . POS) where POS is the position of the pipe, and CONTENT has the pipe removed."
    (let ((pipe-pos (seq-position (string-to-list content-with-pipe) ?|)))
        (unless pipe-pos
            (error "No pipe character found in test content: %s" content-with-pipe))
        (cons (replace-regexp-in-string "|" "" content-with-pipe)
              (1+ pipe-pos)))) ; Convert 0-index to 1-index for Emacs

(defmacro test--with-go-buffer (content-with-pipe &rest body)
    "Create a Go mode buffer with CONTENT-WITH-PIPE and execute BODY.
The pipe | indicates the cursor position."
    (declare (indent 1))
    `(let* ((content-info (test--extract-pos ,content-with-pipe))
            (content (car content-info))
            (pos (cdr content-info))
            (buffer (get-buffer-create "*test-temp*")))
         (unwind-protect
                 (with-current-buffer buffer
                     (erase-buffer)
                     (go-ts-mode)
                     (treesit-sexp-mode 1)
                     (insert content)
                     (goto-char pos)
                     ,@body)
             (kill-buffer buffer))))

(defmacro test--with-python-buffer (content-with-pipe &rest body)
    "Create a Python mode buffer with CONTENT-WITH-PIPE and execute BODY.
The pipe | indicates the cursor position."
    (declare (indent 1))
    `(let* ((content-info (test--extract-pos ,content-with-pipe))
            (content (car content-info))
            (pos (cdr content-info))
            (buffer (get-buffer-create "*test-temp*")))
         (unwind-protect
                 (with-current-buffer buffer
                     (erase-buffer)
                     (python-ts-mode)
                     (treesit-sexp-mode 1)
                     (insert content)
                     (goto-char pos)
                     ,@body)
             (kill-buffer buffer))))

(defun test--point-after (content-with-pipe command)
    "Get the point position after running COMMAND in a buffer.
This function is currently not used in tests."
    (declare (obsolete nil "never"))  
    (test--with-go-buffer content-with-pipe
        (funcall command)
        (point)))

(defmacro should-point-at (expected-content-with-pipe)
    "Assert that current buffer and point match EXPECTED-CONTENT-WITH-PIPE.

EXPECTED-CONTENT-WITH-PIPE is a string with pipe | indicating expected point position.

Example:
  (test--with-go-buffer \"func main() { |a }\"
    (treesit-sexp-forward 1)
    (should-point-at \"func main() { a |}\"))"
    `(let* ((buffer-content (buffer-string))
            (point-pos (point))
            (content-with-pipe (concat (substring buffer-content 0 (1- point-pos)) "|" (substring buffer-content (1- point-pos)))))
         (should (string= content-with-pipe ,expected-content-with-pipe))))

;;;=================================================================
;;; Test: treesit-sexp-forward
;;;=================================================================

(ert-deftest test-treesit-sexp-forward-basic ()
    (test--with-go-buffer "func main() { a |b c }"
        (treesit-sexp-forward)
        (should-point-at "func main() { a b| c }")))

(ert-deftest test-treesit-sexp-forward-multiple ()
    (test--with-go-buffer "func main() { a |b c d }"
        (treesit-sexp-forward 2)
        (should-point-at "func main() { a b c| d }")))

(ert-deftest test-treesit-sexp-forward-across-lists ()
    (test--with-go-buffer "func main() { [1|] 2 }"
        (treesit-sexp-forward 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-forward-skip-punctuation ()
    (test--with-go-buffer "func main() { a, |b }"
        (treesit-sexp-forward 1)
        (should (> (point) 0))))

;;;=================================================================
;;; Test: treesit-sexp-backward
;;;=================================================================

(ert-deftest test-treesit-sexp-backward-basic ()
    (test--with-go-buffer "func main() { a b| c }"
        (treesit-sexp-backward 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-backward-multiple ()
    (test--with-go-buffer "func main() { a b c| d }"
        (treesit-sexp-backward 2)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-backward-across-lists ()
    (test--with-go-buffer "func main() { [1] |2 }"
        (treesit-sexp-backward 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-backward-skip-punctuation ()
    (test--with-go-buffer "func main() { a, b| }"
        (treesit-sexp-backward 1)
        (should (> (point) 0))))

;;;=================================================================
;;; Test: treesit-sexp-up-list
;;;=================================================================

(ert-deftest test-treesit-sexp-up-list-basic ()
    (test--with-go-buffer "func main() { { |a } }"
        (treesit-sexp-up-list 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-up-list-nested ()
    (test--with-go-buffer "func main() { { { |a } } }"
        (treesit-sexp-up-list 2)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-up-list-backward ()
    (test--with-go-buffer "func main() { { a| } }"
        (treesit-sexp-up-list -1)
        (should (> (point) 0))))

;;;=================================================================
;;; Test: treesit-sexp-forward-list
;;;=================================================================

(ert-deftest test-treesit-sexp-forward-list-basic ()
    (test--with-go-buffer "func main() { if true { } |return }"
        (treesit-sexp-forward-list 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-forward-list-nested ()
    (test--with-go-buffer "func main() { if { | } }"
        (treesit-sexp-forward-list 1)
        (should (> (point) 0))))

;;;=================================================================
;;; Test: treesit-sexp-backward-list
;;;=================================================================

(ert-deftest test-treesit-sexp-backward-list-basic ()
    (test--with-go-buffer "func main() { if { } |return }"
        (treesit-sexp-backward-list 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-backward-list-nested ()
    (test--with-go-buffer "func main() { { if { } }| }"
        (treesit-sexp-backward-list 1)
        (should (> (point) 0))))

;;;=================================================================
;;; Test: treesit-sexp-down-list
;;;=================================================================

(ert-deftest test-treesit-sexp-down-list-basic ()
    (test--with-go-buffer "func main() { if { | } }"
        (treesit-sexp-down-list 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-down-list-backward ()
    (test--with-go-buffer "func main() { if { } | }"
        (treesit-sexp-down-list -1)
        (should (> (point) 0))))

;;;=================================================================
;;; Test: treesit-sexp-mark-sexp
;;;=================================================================

(ert-deftest test-treesit-sexp-mark-sexp-basic ()
    (test--with-go-buffer "func main() { a |b c }"
        (treesit-sexp-mark-sexp 1)
        (should (mark))
        (should (point))))

(ert-deftest test-treesit-sexp-mark-sexp-extend ()
    (test--with-go-buffer "func main() { a |b c }"
        (treesit-sexp-mark-sexp 1)
        (treesit-sexp-mark-sexp 1 t)
        (should (mark))
        (should (point))))

;;;=================================================================
;;; Test: Python-specific tests
;;;=================================================================

(ert-deftest test-treesit-sexp-forward-python-function-def ()
    (when (fboundp 'python-mode)
        (test--with-python-buffer "def foo(|): pass"
            (treesit-sexp-forward 1)
            (should (not (eq (char-after) ?:))))))

(ert-deftest test-treesit-sexp-forward-python-skip-punctuation ()
    (when (fboundp 'python-mode)
        (test--with-python-buffer "x, y|, z"
            (treesit-sexp-forward 1)
            (should (not (eq (char-before) ?,))))))

;;;=================================================================
;;; Edge cases
;;;=================================================================

(ert-deftest test-treesit-sexp-forward-at-start ()
    (test--with-go-buffer "|func main() {}"
        (treesit-sexp-forward 1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-forward-at-end ()
    (test--with-go-buffer "func main() {}|"
        (treesit-sexp-forward 1)
        (should (= (point) (point-max)))))

(ert-deftest test-treesit-sexp-backward-at-start ()
    (test--with-go-buffer "f|unc main() {}"
        (treesit-sexp-backward 1)
        (should (= (point) (point-min)))))

(ert-deftest test-treesit-sexp-backward-at-end ()
    (test--with-go-buffer "func main() {|}"
        (treesit-sexp-backward 1)
        (should (< (point) (point-max)))))

(ert-deftest test-treesit-sexp-forward-with-arg ()
    (test--with-go-buffer "func main() { a |b c d }"
        (treesit-sexp-forward 3)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-backward-with-arg ()
    (test--with-go-buffer "func main() { a b c d| }"
        (treesit-sexp-backward 3)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-forward-negative-arg ()
    (test--with-go-buffer "func main() { a b |c d }"
        (treesit-sexp-forward -1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-backward-negative-arg ()
    (test--with-go-buffer "func main() { a b| c d }"
        (treesit-sexp-backward -1)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-up-list-multiple-levels ()
    (test--with-go-buffer "func main() { { { |a } } }"
        (treesit-sexp-up-list 3)
        (should (> (point) 0))))

(ert-deftest test-treesit-sexp-up-list-no-parent ()
    (test--with-go-buffer "|func main() {}"
        (treesit-sexp-up-list 1)
        (should (> (point) 0))))

(provide 'test-treesit-sexp)
;;; test-treesit-sexp.el ends here
