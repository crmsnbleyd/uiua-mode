;;; uiua-repl.el --- SLIME-style REPL interaction for Uiua -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; URL: https://github.com/crmsnbleyd/uiua-mode

;;; Commentary:

;; A comint-based REPL for Uiua plus `uiua-repl-mode', a minor mode
;; that sends code from `uiua-mode' buffers to it.

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'comint)
(require 'subr-x)
(require 'uiua-mode)

(defcustom uiua-repl-persistent-stack nil
  "When non-nil, values stay on the stack from one line to the next.
When nil, every line starts with an empty stack."
  :type 'boolean
  :group 'uiua)

(defconst uiua-repl--sentinel "\x1e"
  "Line sent after each input to mark the end of Uiua's reply.
It holds only the record separator character (RS), which `uiua repl'
rejects before parsing, quoting it back in the error report.")

(defun uiua-repl--encode (source-code)
  "Return SOURCE-CODE as a single uiua repl input, joining its lines with `\\'.
Add `uiua-repl--sentinel' to indicate end of input.'
Return nil if SOURCE-CODE is blank."
  (when (string-match-p (regexp-quote uiua-repl--sentinel) source-code)
    (user-error "Input cannot contain record separator (\\x1e)"))
  
  (let ((code (string-trim-right source-code)))
    (unless (string-empty-p code)
      (cl-loop for (line . rest) on (split-string code "\n")
               concat (if rest
                          (concat line "\\\n")
                        (concat line "\n" uiua-repl--sentinel "\n"))))))

(defun uiua-repl--send (proc source-code)
  "Encode SOURCE-CODE and send result to (PROCESS-SEND-STRING PROC).
Single-threaded, the caller makes sure no other request is in flight.
Returns `t' when a reply is sent successfully."
  (when-let* ((encoded (uiua-repl--encode source-code)))
    (process-send-string proc encoded) t))


(defun uiua-repl--take-reply (pending-text)
  "Take the first complete reply from the beginning of PENDING-TEXT.
Return (REPLY . REST), where the input is split by the sentinel block.
Return nil when PENDING-TEXT does not hold a complete sentinel block."
  (when (string-match
	 ;; match the error thrown by our sentinel
	 (concat "^Error: .*\n"
		 ".*\n"
		 ".*" uiua-repl--sentinel ".*\n"
		 ".*\n")
	 pending-text)
    (cons (substring pending-text 0 (match-beginning 0))
	  (substring pending-text (match-end 0)))))

(defun uiua-repl--dispatch (_proc reply)
  "Handle one complete REPLY from the REPL."
  (message "%s" (string-trim-right reply)))

(defun uiua-repl--filter (proc output)
  "Collect OUTPUT from PROC and dispatch each complete reply in order.
Text after the last complete reply stays in PROC's `pending-text'
property until the rest of it arrives."
  (process-put proc 'pending-text
               (concat (or (process-get proc 'pending-text) "") output))
  (let (split)
    (while (setq split (uiua-repl--take-reply
                        (process-get proc 'pending-text)))
      (process-put proc 'pending-text (cdr split))
      (uiua-repl--dispatch proc (car split)))))

(defvar uiua-repl-mode-map (make-sparse-keymap)
  "Keymap for `uiua-repl-mode'.")

;;;###autoload
(define-minor-mode uiua-repl-mode
  "Send Uiua code from this buffer to the REPL.

\\{uiua-repl-mode-map}"
  :lighter (:eval (if uiua-repl-persistent-stack " Uiua[p]" " Uiua[c]"))
  :keymap uiua-repl-mode-map)

(provide 'uiua-repl)

;;; uiua-repl.el ends here
