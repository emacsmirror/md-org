;;; md-org.el --- Convert Md to Org -*- lexical-binding:t -*-

;; Author: Erica Lina Qi (Zenie) <EricaLinaQi@posteo.com>
;; Copyright (C) 2025 Erica Lina Qi <EricaLinaQi@posteo.com>
;;
;; Package-Requires: ((emacs "29.1") (f "0.21.0"))
;; Keywords: convenience
;; URL: https://codeberg.org/ZeniesQis/md-org.git
;; Version: 0.1
;; SPDX-License-Identifier: GPL-2.0-or-later
;; Separator: -

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; 
;; A few ways to convert Markdown into Org.
;; 
;; Convert markdown files on load, from a buffer, a region or one file into
;; another. A small interface to Pandoc to avoid looking at Markdown.
;;
;; This came from my project persp-topics. Persp-topics had a need
;; to not worry about the type of readme being found and read. It
;; was doubling the work and was less friendly.
;;
;; This does require the `pandoc' executable to be installed.
;; Pandoc can be found here: https://pandoc.org
;;
;; I also found myself reading a really long and detailed README in
;; Markdown and just wished it was in Org instead. Persp-topics really
;; only needed the `md-org-find-readme' function. But all the rest
;; came along the development path to that goal. So here we have
;; A set of functions that can convert Markdown to Org. It can
;; convert a file to another file, a buffer or a region, and
;; It has  `org-md-find-file' that will load Markdown files as Org, but
;; behaves the same as `find-file' otherwise.
;;
;; I think that covers most things people want to do.  There is one
;; option everywhere and that is `wrap-preserve'  if true that option
;; will be added to the pandoc command.
;; 
;; In addition to everything else, I wanted a better experience with
;; Readme files. Markdown to be specific. The templates have the
;; ability to find a README.md or .org and load them as wished.
;; I wished for markdown files to be loaded as Org files. So that works.
;; Along the way a few other useful functions fell out.
;; 
;; - md-org-find-readme    - for the templates.
;; - md-org-find-file      - Does the work for find-readme.
;; - md-org-buffer         - Because I could.
;; - md-org-md-region      - Because it was easy after buffer->org.
;; - md-org-shell-command-on-buffer - because I needed it above.
;; - md-org-file           - converts files. - I started there.
;; 
;;; Code:

(require 'f)

(defun md-org-find-readme (&optional convert wrap-preserve)
  "Try to find a readme file in the current directory.
if CONVERT and the file is markdown, and pandoc is installed,
convert to org and load that instead.
If WRAP-PRESERVE is t then do so.

This requires `pandoc' to be installed on your system."
  (interactive)
  (let* ((is-md (f-file? "README.md"))
         (is-org (f-file? "README.org"))
         (convert-it (and is-md convert (not is-org))))
    
    (if convert-it
        (md-org-find-file "README.md" wrap-preserve)
      (if is-org
          (find-file "README.org")
        (find-file "README.md")))))

(defun md-org-make-pandoc-cmd (wrap-preserve)
  "Create the pandoc command for markdown with WRAP-PRESERVE or not."
  (let ((wrap-preserve (if wrap-preserve "--wrap=preserve" "")))
    (format "pandoc -f markdown -t org %s" wrap-preserve)))

(defun md-org-region (start end &optional wrap-preserve output-buffer)
  "Convert region from markdown to org.
Using the region interface from START to END.
Adds WRAP-PRESERVE if set. Directs to OUTPUT-BUFFER if given."
  (interactive "r")
  (let* ((pandoc (md-org-make-pandoc-cmd  wrap-preserve))
         (output-buffer (or output-buffer t)))
    (shell-command-on-region start end pandoc output-buffer t)))

(defun md-org-buffer (&optional buffer wrap-preserve)
  "Convert a markdown BUFFER to a new org buffer.
If WRAP-PRESERVE is set changes the pandoc command accordingly.
Defaults to converting the current buffer. Creates a new buffer with the
same name, but with an .org extension."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (name (buffer-name buffer))
         (extension (file-name-extension name))
         (base-name (file-name-base name))
         (new-name (format "%s.org" base-name)))
    
    (if (equal extension "md")
        (progn
          (md-org-shell-command-on-buffer
           buffer
           (md-org-make-pandoc-cmd wrap-preserve) new-name)
          (pop-to-buffer new-name)
          (org-mode))
      (message "Md-Org: Can only convert markdown buffers."))))

(defun md-org-shell-command-on-buffer (buffer command &optional output-buffer)
  "Run shell COMMAND on contents of BUFFER, direct output to OUTPUT-BUFFER."
  (interactive)
  (with-current-buffer buffer
    (shell-command-on-region (point-min) (point-max)
                             command
                             output-buffer)))

(defun md-org-find-file (filename &optional wrap-preserve)
  "Find a markdown file with FILENAME, convert and load it as an org file.
If WRAP-PRESERVE is true then do that.
If called interactively prompts for a file name.
If file is not markdown the file is simply loaded.
If the file is markdown but pandoc is not available then
the file is loaded as markdown."
  
  (interactive
   (list
    (read-file-name "File name:")))

  (let ((pandoc (executable-find "pandoc"))
        (markdown (equal (file-name-extension filename) "md")))
    
    (if (not markdown)
        (find-file filename)
      
      (if (not pandoc)
          (progn
            (message "Md-Org: Unable to convert %s without pandoc." filename)
            (find-file filename))

        (let* ((buffer-name (format "%s.org" (file-name-base filename)) )
               (cmd-format (concat (md-org-make-pandoc-cmd wrap-preserve) " %s"))
               (pandoc (format cmd-format filename)))
          (with-current-buffer (get-buffer-create buffer-name )
            (pop-to-buffer buffer-name)
            (shell-command pandoc buffer-name)
            (org-mode)))))))

(defun md-org-file (md-file org-file &optional wrap-lines)
  "Convert MD-FILE to ORG-FILE.
If WRAP-LINES is t then do so.

This requires `pandoc' to be installed on your system."
  (interactive
   (list
    (read-file-name "Markdown file name:")
    (read-file-name "Org file name:")))
  
  (let* ((pandoc (executable-find "pandoc"))
         (arg-format "pandoc -f markdown -t org %s -o %s %s")
         (wrap-lines (if wrap-lines
                         "--wrap=preserve"
                       ""))
         (is-md (f-file? md-file))
         (convert-it (and pandoc is-md)))

    (cond ((not is-md)
           (message
            "md-org: md->org, file does not exist: %s" md-file))
          ((not pandoc)
           (message
            "md-org: md->org, Cannot convert %s, pandoc not found."
            md-file)))

    (if convert-it
        (shell-command
         (format arg-format wrap-lines org-file md-file)))))

(provide 'md-org)
;;; md-org.el ends here
