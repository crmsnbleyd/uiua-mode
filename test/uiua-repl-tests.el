;;; uiua-repl-tests.el --- Tests for uiua-repl -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests tagged `:uiua' need the `uiua' binary and are skipped without it.

;;; Code:

(require 'ert)
(require 'uiua-repl)

;;; Helpers

(defun uiua-repl-tests--wait-for (pred &optional timeout)
  "Process output until PRED returns non-nil or TIMEOUT seconds pass.
Return the last value of PRED."
  (let ((deadline (+ (float-time) (or timeout 5)))
        result)
    (while (and (not (setq result (funcall pred)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    result))

(defmacro uiua-repl-tests--with-process (spec &rest body)
  "Run BODY with a pipe process and its collected output.
SPEC is (PROC OUTPUT COMMAND): PROC is bound to the process running
COMMAND, and OUTPUT to a function returning everything it has
written so far, stdout and stderr together."
  (declare (indent 1))
  (let ((proc (nth 0 spec))
        (output (nth 1 spec))
        (command (nth 2 spec))
        (acc (make-symbol "acc"))) ;; gensym for emacs
    `(let* ((,acc "")
            ;; talk via pipe
            (,proc (make-process
                    :name "uiua-repl-test"
                    :command ,command
                    :connection-type 'pipe
                    :noquery t
                    :filter (lambda (_proc string)
                              (setq ,acc (concat ,acc string)))))
            (,output (lambda () ,acc)))
       (unwind-protect
           (progn ,@body)
         (delete-process ,proc)))))

;;; Tests

(ert-deftest uiua-repl-test-encode ()
  "Lines are joined with `\\' and the sentinel line ends the input."
  (let ((rs uiua-repl--sentinel))
    (dolist (case `(("+ 1 2"            ,(concat "+ 1 2\n" rs "\n"))
                    ("+ 1 2\n"          ,(concat "+ 1 2\n" rs "\n"))
                    ("+ 1 2\n\n"        ,(concat "+ 1 2\n" rs "\n"))
                    ("+ 1 2\n  \n"      ,(concat "+ 1 2\n" rs "\n"))
                    ("F ← (\n  +1\n)"   ,(concat "F ← (\\\n  +1\\\n)\n" rs "\n"))
                    ;; an inner blank line is kept
                    ("1\n\n2"           ,(concat "1\\\n\\\n2\n" rs "\n"))
                    ;; a line already ending in `\' gets one more;
                    ;; the REPL strips only one
                    ("a\\\nb"           ,(concat "a\\\\\nb\n" rs "\n"))
                    ;; leading whitespace is significant and kept
                    ("  1"              ,(concat "  1\n" rs "\n"))))
      (should (equal (uiua-repl--encode (car case)) (cadr case))))))

(ert-deftest uiua-repl-test-encode-blank ()
  "Blank input encodes to nil."
  (dolist (code '("" " " "\n" "\n\n" "  \n\t\n"))
    (should-not (uiua-repl--encode code))))

(ert-deftest uiua-repl-test-encode-blank-in-uiua-buffer ()
  "Blank input is nil even under `uiua-mode's syntax table."
  (with-temp-buffer
    (uiua-mode)
    (dolist (code '("\n" "\n\n" "  \n"))
      (should-not (uiua-repl--encode code)))
    (should (equal (uiua-repl--encode "1\n\n")
                   (concat "1\n" uiua-repl--sentinel "\n")))))

(ert-deftest uiua-repl-test-encode-rejects-sentinel ()
  "Code containing the sentinel character is refused."
  (should-error (uiua-repl--encode (concat "a" uiua-repl--sentinel "b"))
                :type 'user-error))

;;; `uiua-repl--send'

(ert-deftest uiua-repl-test-send-writes-encoding ()
  "The process receives exactly the encoded input."
  (skip-unless (executable-find "cat"))
  (uiua-repl-tests--with-process (proc output '("cat"))
    (let ((expected (uiua-repl--encode "F ← (\n  +1\n)")))
      (should (uiua-repl--send proc "F ← (\n  +1\n)"))
      (should (uiua-repl-tests--wait-for
               (lambda () (>= (length (funcall output)) (length expected)))))
      (should (equal (funcall output) expected)))))

(ert-deftest uiua-repl-test-send-blank-writes-nothing ()
  "Blank input sends nothing and returns nil."
  (skip-unless (executable-find "cat"))
  (uiua-repl-tests--with-process (proc output '("cat"))
    (should-not (uiua-repl--send proc "  \n"))
    ;; write a marker to check it's the only write
    (process-send-string proc "MARK\n")
    (should (uiua-repl-tests--wait-for
             (lambda () (string-suffix-p "MARK\n" (funcall output)))))
    (should (equal (funcall output) "MARK\n"))))

(ert-deftest uiua-repl-test-send-rejects-sentinel ()
  "Code containing the sentinel is refused before anything is written."
  (skip-unless (executable-find "cat"))
  (uiua-repl-tests--with-process (proc output '("cat"))
    (should-error (uiua-repl--send proc (concat "1" uiua-repl--sentinel))
                  :type 'user-error)
    (process-send-string proc "MARK\n")
    (should (uiua-repl-tests--wait-for
             (lambda () (string-suffix-p "MARK\n" (funcall output)))))
    (should (equal (funcall output) "MARK\n"))))

(ert-deftest uiua-repl-test-uiua-sentinel-round-trip ()
  "uiua repl -p answers the sentinel with an error quoting it."
  :tags '(:uiua)
  (skip-unless (executable-find "uiua"))
  (uiua-repl-tests--with-process (proc output '("uiua" "repl" "-p"))
    (uiua-repl--send proc "+ 1 2")
    (should (uiua-repl-tests--wait-for
             (lambda () (string-search uiua-repl--sentinel (funcall output)))
             10))
    (should (string-match-p "^3$" (funcall output)))))

(ert-deftest uiua-repl-test-uiua-multiline-block ()
  "A multi-line definition sent in one go behaves as if in a file."
  :tags '(:uiua)
  (skip-unless (executable-find "uiua"))
  (uiua-repl-tests--with-process (proc output '("uiua" "repl" "-p"))
    (uiua-repl--send proc "F ← (\n  +1\n  ×2\n)")
    (should (uiua-repl-tests--wait-for
             (lambda () (string-search uiua-repl--sentinel (funcall output)))
             10))
    (uiua-repl--send proc "F 3")
    (should (uiua-repl-tests--wait-for
             ;; one sentinel per request. wait for the second.
             (lambda ()
               (>= (cl-count (aref uiua-repl--sentinel 0) (funcall output)) 2))
             10))
    (should (string-match-p "^8$" (funcall output)))))

(provide 'uiua-repl-tests)

;;; uiua-repl-tests.el ends here
