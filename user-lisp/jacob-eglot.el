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
    (let* ((port (incf jacob-sbt-port-number)))
      (push (cons project port) jacob-sbt-port-table)
      (with-temp-buffer
        (insert (format "-jvm-debug %d" port))
        (write-file (file-name-concat (project-root project) ".sbtopts")))
      `("metals"
        "-Dsbt.supershell=false"
        :initializationOptions (:isHttpEnabled t)))))

;;;###autoload
(defun jacob-eglot-metals-shutdown-sbt-server (server &rest _args)
  "Stop any associated sbt server associated to SERVER.

Intended as an advice :before `eglot-shutdown'."
  (let* ((default-directory (project-root (eglot--project server))))
    (ignore-errors (sbt-command "shutdown"))))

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
