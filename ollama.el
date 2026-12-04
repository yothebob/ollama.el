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

;; Simple HTTP chat client for Ollama and Llama App.
;; When using Llama App, start the server with:
;;   llama serve -hf <model>
;; Then adjust *bb-llama-url* accordingly.

;;; Code:

(require 'json)

(defgroup bb-ollama nil
  "Customization group for the *ollama* package."
  :group 'applications)

(defcustom *bb-ollama-url* "http://localhost:9931/v1/chat/completions"
     "REST chat endpoint. Defaults to Llama App (port 9931).
For Ollama, set to \"http://localhost:11434/api/chat\"."
     :type    '(string)
     :group   'bb-ollama)

(defcustom *bb-ollama-temperature* 0.5
     "Temperature."
     :type    '(float)
     :group   'bb-ollama)

(defcustom *bb-ollama-model* "local-model"
     "Model name."
     :type    '(string)
     :group   'bb-ollama)

(defvar *bb-llama-conversation* '()
  "Conversation history buffer.")

(defun bb--ollama-render (response-json)
  "Render RESPONSE-JSON into buffers.
Handles both Llama OpenAI format and Ollama native format."
  (let* ((choices (or (alist-get 'choices response-json) '()))
         (message   (car (if (and choices (listp choices))
                             choices
                           '())) )
         (inner-msg (or (alist-get 'message (or message (list))) '()))
         (content   (alist-get 'content inner-msg))
         (thinking  (or (alist-get 'reasoning_content inner-msg)
                        (alist-get 'thinking inner-msg))))

    (when content
      (with-current-buffer (get-buffer-create "*Llama Response*")
        (erase-buffer)
        (insert content)
        (goto-char (point-min))
        (org-mode)
        (display-buffer (current-buffer))))

    (when thinking
      (with-current-buffer (get-buffer-create "*Llama Thought*")
        (erase-buffer)
        (insert thinking)
        (goto-char (point-min))
        (org-mode)))))

(defun bb-ask-ollama ()
  "Interactive chat. Works with both Llama App and Ollama."
  (interactive)
  (when (y-or-n-p "Start new conversation? ")
    (setq *bb-llama-conversation* nil))
  (let ((prompt (concat "PLEASE answer concisely, and in org mode: " (read-string "Prompt: "))))
    (if (string-empty-p prompt)
        (message "Empty prompt. Aborting.")
      (progn
        (push prompt *bb-llama-conversation*)
        (let* ((messages
                (mapcar (lambda (m)
                          `((role . "user")
                            (content . ,m)))
                        (reverse *bb-llama-conversation*)))
               (payload
                (json-encode
                 `((model . ,*bb-ollama-model*)
                   (messages . ,messages)
                   (temperature . ,*bb-ollama-temperature*)
                   (stream . ,nil))))
               (buffer (generate-new-buffer "*ollama-raw*"))
               (proc
                (make-process
                 :name "ollama"
                 :buffer buffer
                 :command (list "curl"
                                "-s"
                                "-X" "POST"
                                "-H" "Content-Type: application/json"
                                "-d" payload
                                *bb-ollama-url*)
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
                               (bb--ollama-render response))
                           (error
                            (message "JSON parse error: %s" err)))))
                     (kill-buffer (process-buffer process)))))))
          (message "Sending to %s..."
                   (if (string-match "9931" *bb-ollama-url*)
                       "Llama"
                     "Ollama")))))))

(global-set-key (kbd "C-c o l") 'bb-ask-ollama)

(provide 'ollama)
;;; ollama.el ends here
