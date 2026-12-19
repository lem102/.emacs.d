;;; jacob-eshell.el --- Eshell utilities -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;; TODO: a thing that detects if a shell command is running for longer than 30 seconds and if so sends a notification when it has completed.

(require 'esh-mode)

(defun jacob-eshell-windows-confirm-terminate-batch-job ()
  "Type y and enter to terminate batch job after sending ^C."
  (when (not (null eshell-process-list))
    (insert "y")
    (eshell-send-input)))

(defun eshell/jacob-user-list ()
  "Print list of users on the current system."
  (shell-command-to-string "lslogins"))

(defun eshell/jacob-user-groups (&optional user)
  "Print list of groups that USER belongs to."
  (shell-command-to-string (format "id -nG %s" (if user user ""))))

(defun eshell/jacob-yay-install ()
  "Install the Arch AUR helper called \"yay\"."
  (let* ((default-directory "~/dev/"))
    (shell-command-to-string "git clone https://aur.archlinux.org/yay.git")
    (let* ((default-directory "~/dev/yay/"))
      (async-shell-command "makepkg -si"))))

(defun jacob-trim-media ()
  "Trim a media file using `ffmpeg'."
  (interactive)
  (let* ((input-file (read-file-name "Input file: "))
         (output-file (read-file-name "Output file: " default-directory (file-name-nondirectory input-file)))
         (start-time   (read-string "Start time (HH:MM:SS): " "00:00:00"))
         (end-time   (read-string "End time (HH:MM:SS): " "00:01:00"))
         (command (format "ffmpeg -i %s -ss %s -to %s -c copy %s"
                          input-file
                          start-time
                          end-time
                          output-file)))
    (async-shell-command command "*ffmpeg-trim*")))

(provide 'jacob-eshell)

;;; jacob-eshell.el ends here
