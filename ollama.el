;;; ollama.el --- Simple Ollama rest integration         -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Brandon Brodrick

;; Author: Brandon Brodrick <bbrodrick@parthenonsoftware.com>
;; Keywords: tools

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

;;; Code:

(setq *ollama-conversation* '())
(defgroup bb-ollama nil
  "Customization group for the *ollama* package."
  :group 'applications)

(defcustom *bb-ollama-url* "http://localhost:11434/api/chat"
     "Ollama rest URL."
     :type    '(string)
     :group   'bb-ollama)

(defcustom *bb-ollama-model* "gpt-oss:120b-cloud"
     "Ollama Model."
     :type    '(string)
     :group   'bb-ollama)


(require 'json)

(defun bb--ollama-render (response-json)
  "Render RESPONSE-JSON into buffers."
  (let* ((message (alist-get 'message response-json))
         (content (alist-get 'content message))
         (thinking (alist-get 'thinking message)))

    (when content
      (with-current-buffer (get-buffer-create "*Ollama Response*")
        (erase-buffer)
        (insert content)
        (goto-char (point-min))
        (org-mode)
        (display-buffer (current-buffer))))

    (when thinking
      (with-current-buffer (get-buffer-create "*Ollama Thought*")
        (erase-buffer)
        (insert thinking)
        (goto-char (point-min))
        (org-mode)))))

(defun bb-ask-ollama ()
  "Interactive Ollama chat, I am ashamed to say chatgpt made some pretty good improvements."
  (interactive)
  (when (yes-or-no-p "Start new conversation? ")
    (setq *ollama-conversation* nil))
  (let ((prompt (concat "PLEASE answer concisely, and in org mode: " (read-string "Prompt: "))))
    (if (string-empty-p prompt)
        (message "Empty prompt. Aborting.")
      (progn
        (push prompt *ollama-conversation*)
        (let* ((messages
                (mapcar (lambda (m)
                          `((role . "user")
                            (content . ,m)))
                        (reverse *ollama-conversation*)))
               (payload
                (json-encode
                 `((model . ,*bb-ollama-model*)
                   (messages . ,messages)
                   (stream . :json-false))))
               (buffer (generate-new-buffer "*ollama-raw*"))
               (proc
                (make-process
                 :name "ollama"
                 :buffer buffer
                 :command (list "curl"
                                "-s"
                                *bb-ollama-url*
                                "-d" payload)
                 :noquery t
                 :sentinel
                 (lambda (process _event)
                   (when (eq (process-status process) 'exit)
                     (with-current-buffer (process-buffer process)
                       (goto-char (point-min))
                       (let ((json-object-type 'alist)
                             (json-array-type 'list)
                             (json-key-type 'symbol))
                         (condition-case err
                             (let ((response (json-read)))
                               (bb--ollama-render response)
                               (start-process "ollama-stop" nil
                                              "ollama" "stop" *bb-ollama-model*))
                           (error
                            (message "JSON parse error: %s" err)))))
                     (kill-buffer (process-buffer process)))))))
          (message "Sending to Ollama..."))))))

(global-set-key (kbd "C-c o l") 'bb-ask-ollama)
(provide 'ollama)
;;; ollama.el ends here
