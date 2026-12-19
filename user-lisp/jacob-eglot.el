;;; jacob-eglot.el --- Utilities for `eglot'  -*- lexical-binding: t; -*-

;;; Commentary:
;;

;;; Code:

(require 'eglot)
(require 'jacob-scala)
(require 'jacob-project)

(defun jacob-eglot-yank ()
  "Yank text into the buffer, attempt to fix any import issues."
  (interactive)
  (let ((start (point)))
    (cl-flet ((handle-code-actions (_connection origin &key kind)
                (when (and (eq origin 'server)
                           (eq kind 'notification))
                  (eglot-code-actions start (point) nil "INTERACTIVE")
                  (remove-hook 'jsonrpc-event-hook #'handle-code-actions))))
      (yank)
      (save-buffer)
      (add-hook 'jsonrpc-event-hook #'handle-code-actions))))

;;;###autoload
(defun jacob-eglot-remove-ret-character-from-buffer (&rest _)
  "Remove all occurences of ^M from the buffer.

    Useful for deleting ^M after `eglot-code-actions'."
  (save-excursion
    (goto-char (point-min))
    (while (search-forward (char-to-string ?\) nil t)
      (replace-match ""))))

;;;###autoload
(defun jacob-eglot-xref-backend ()
  "Custom eglot xref backend.
Disables the eglot backend when inside a `.g8' template."
  (unless (string-match-p ".g8" default-directory)
    'eglot))

(defun jacob-eglot-metals-bsp-switch ()
  "Call the bsp-switch command on the metals server."
  (interactive)
  (jsonrpc-notify (eglot-current-server)
                  :workspace/executeCommand
                  (list :command "bsp-switch")))

(defvar jacob-sbt-port-number 22200
  "Next port number for an sbt server to use."
  ;; we can try reserve 22200 to 22299 for sbt servers
  ;; probably simple enough to use port 22200 initially then increment for each new server
  )

(defvar jacob-sbt-port-table nil
  "Alist of sbt buffers to port numbers.")

;;;###autoload
(defun jacob-eglot-metals-start-sbt (_interactive project)
  "In the current PROJECT start metals and sbt.

The idea being that they will establish a connection between each other."
  (save-window-excursion
    (message "Starting sbt...")
    (let* ((port (incf jacob-sbt-port-number))
           (sbt:program-options (list "-Dsbt.supershell=false"
                                      "-jvm-debug"
                                      (number-to-string port)))
           (sbt-buffer (jacob-project-sbt project))) ; start sbt in the project
      (push (cons (buffer-name sbt-buffer) port) jacob-sbt-port-table) ; record the port used for later...
      (with-current-buffer sbt-buffer
        (while (not (re-search-forward "\\(started sbt server\\|starting sbt server in the background\\)" nil "NOERROR")) ; wait for sbt to start its server
          ;; TODO: handle existing sbt server (kill and start new one)
          (accept-process-output)
          (goto-char (point-min)))))
    (message "Sbt started. Starting metals...")
    '("metals" :initializationOptions (:isHttpEnabled t))))

;;;###autoload
(defun jacob-eglot-metals-shutdown-sbt-server (server &rest _args)
  "Stop any associated sbt server associated to SERVER.

Intended as an advice :before `eglot-shutdown'."
  (when-let* ((nickname (eglot-project-nickname server))
              (sbt-buffer (seq-find (lambda (buffer)
                                      (string-match-p (format "\\*sbt\\*<~.*%s/>"
                                                              nickname)
                                                      (buffer-name buffer)))
                                    (buffer-list))))
    (kill-buffer sbt-buffer)))

;; TODO: is this needed anymore?
;; no i think it is builtin!
(cl-defmethod eglot-client-capabilities :around (server)
  "Try add support for workspace/willRenameFiles notification."
  (let* ((base (cl-call-next-method)))
    (setf (cl-getf (cl-getf (cl-getf base :workspace)
                            :fileOperations)
                   :willRename)
          t)
    base))

;; i have added this ^implementation^. i wonder how eglot will then function given there is no implementation....

(cl-defmethod eglot-handle-notification
  (_server (_method (eql workspace/didRenameFiles))
           &allow-other-keys)
  ;; is this needed? or is this to handle a notification from the server?
  "Handle the workspace/willRenameFiles notification."
  (debug nil "jacob just did a sick rename"))

(defun jacob-eglot--after-set-visited-file-name-hook ()
  "Maybe send workspace/willRenameFiles to server.

Intended to be an advice :after `eglot--after-set-visited-file-name-hook'."
  (when (and eglot--managed-mode buffer-file-name)
    (jacob-eglot--signal-workspace/willRenameFiles)))

(advice-add #'eglot--after-set-visited-file-name-hook :after #'jacob-eglot--after-set-visited-file-name-hook)

(defun jacob-eglot--signal-workspace/willRenameFiles ()
  "Send workspace/willRenameFiles to server."
  (let* ((new-file (eglot-path-to-uri (buffer-file-name))) ; HACK: temp hack, won't work if renamed outside of current dir (which is whole point orz)
         (dir (file-name-directory new-file)))
    (eglot--request (eglot--current-server-or-lose)
                    :workspace/willRenameFiles `( :files [( :oldUri ,(file-name-concat dir (buffer-last-name)) ; TODO: how to get previous name of the file before rename?
                                                            :newUri ,new-file)]))))

(provide 'jacob-eglot)

;;; jacob-eglot.el ends here
