;;; uiua-repl.el --- SLIME-style REPL interaction for Uiua -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; URL: https://github.com/crmsnbleyd/uiua-mode

;;; Commentary:

;; A comint-based REPL for Uiua plus `uiua-repl-mode', a minor mode
;; that sends code from `uiua-mode' buffers to it.

;;; Code:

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
Returns t when a reply is sent successfully."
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

(defun uiua-repl--start (proc)
  "Send PROC a lone sentinel, so its banner comes back as a reply to drop."
  (process-put proc 'state 'starting)
  (process-send-string proc (concat uiua-repl--sentinel "\n")))

(defun uiua-repl--request (proc source-code callback)
  "Queue SOURCE-CODE for PROC and call CALLBACK with its reply."
  (process-put proc 'queue
               (append (process-get proc 'queue)
                       (list (cons source-code callback))))
  (uiua-repl--pump proc))

(defun uiua-repl--pump (proc)
  "Send the next queued request to PROC if it is idle."
  (while (and (eq (process-get proc 'state) 'idle)
              (process-get proc 'queue))
    (pcase-let ((`(,source-code . ,callback) (pop (process-get proc 'queue))))
      (if (uiua-repl--send proc source-code)
          (progn (process-put proc 'callback callback)
                 (process-put proc 'state 'eval))
        (with-demoted-errors "uiua-repl: %S"
          (funcall callback ""))))))

(defun uiua-repl--dispatch (proc reply)
  "Handle REPLY from PROC according to its state."
  (pcase (process-get proc 'state)
    ('starting
     (process-put proc 'state 'idle)
     (uiua-repl--pump proc))
    ('eval
     (let ((callback (process-get proc 'callback)))
       (process-put proc 'callback nil)
       (process-put proc 'state 'idle)
       (with-demoted-errors "uiua-repl: %S"
         (funcall callback reply))
       (uiua-repl--pump proc)))
    (_
     (message "uiua-repl: unexpected output: %s"
              (string-trim-right reply)))))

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

(defconst uiua-repl--prompt "uiua> "
  "Prompt shown in the REPL buffer.")

(defun uiua-repl--comint-send (proc input)
  "Send INPUT to PROC and print the reply."
  (uiua-repl--request proc input
                      (lambda (reply)
                        (comint-output-filter
                         proc (concat reply uiua-repl--prompt)))))

(define-derived-mode uiua-inferior-mode comint-mode "Inferior Uiua"
  "Major mode for the Uiua REPL buffer."
  (setq-local comint-input-sender #'uiua-repl--comint-send)
  (setq-local comint-prompt-regexp
              (concat "^" (regexp-quote uiua-repl--prompt))))

(defun uiua-repl--buffer ()
  "Return the REPL buffer, starting the REPL if needed."
  (let ((buffer (get-buffer-create "*uiua*")))
    (unless (comint-check-proc buffer)
      ;; uiua prints a prompt when TERM is dumb or unset.
      (let ((process-connection-type nil)
            (comint-terminfo-terminal "xterm"))
        (make-comint-in-buffer "uiua" buffer uiua-command nil "repl" "-p"))
      (with-current-buffer buffer
        (uiua-inferior-mode))
      (let ((proc (get-buffer-process buffer)))
        (set-process-filter proc #'uiua-repl--filter)
        (uiua-repl--start proc)
        (comint-output-filter proc uiua-repl--prompt)))
    buffer))

;;;###autoload
(defun uiua-repl ()
  "Switch to the Uiua REPL, starting it if needed, and return its buffer."
  (interactive)
  (pop-to-buffer (uiua-repl--buffer)))

(defun uiua-repl--send-code (code)
  "Send CODE to the REPL and print it there with its reply."
  (let ((proc (get-buffer-process (uiua-repl--buffer)))
        (code (string-trim code "\\(?:[ \t]*\n\\)*")))
    (uiua-repl--request
     proc code
     (lambda (reply)
       (comint-output-filter
        proc (concat code "\n" reply uiua-repl--prompt))))))

(defun uiua-repl-send-region (start end)
  "Send the region between START and END to the REPL."
  (interactive "r")
  (uiua-repl--send-code (buffer-substring-no-properties start end)))

(defun uiua-repl-send-buffer ()
  "Send the buffer to the REPL."
  (interactive)
  (uiua-repl-send-region (point-min) (point-max)))

(defun uiua-repl-send-paragraph ()
  "Send the paragraph at point to the REPL."
  (interactive)
  (save-excursion
    (let ((end (progn (forward-paragraph) (point))))
      (uiua-repl-send-region (progn (backward-paragraph) (point)) end))))

(defvar uiua-repl-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-z") #'uiua-repl)
    (define-key map (kbd "C-c C-c") #'uiua-repl-send-paragraph)
    (define-key map (kbd "C-c C-r") #'uiua-repl-send-region)
    (define-key map (kbd "C-c C-k") #'uiua-repl-send-buffer)
    map)
  "Keymap for `uiua-repl-mode'.")

;;;###autoload
(define-minor-mode uiua-repl-mode
  "Send Uiua code from this buffer to the REPL.

\\{uiua-repl-mode-map}"
  :lighter (:eval (if uiua-repl-persistent-stack " Uiua[p]" " Uiua[c]"))
  :keymap uiua-repl-mode-map)

(provide 'uiua-repl)

;;; uiua-repl.el ends here
