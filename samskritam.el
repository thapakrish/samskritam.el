;;; samskritam.el --- Sanskrit dictionaries, grammar, translation, and input -*- lexical-binding: t -*-

;; Copyright (C) 2022 Krishna Thapa

;; Description: Sanskrit dictionaries, grammar, translation, and input
;; Author: Krishna Thapa <thapakrish@gmail.com>
;; URL: https://github.com/thapakrish/samskritam
;; Version: 0.4.0
;; Package-Requires: ((emacs "28.1") (transient "0.3.0"))
;; Keywords: samskrit, sanskrit, संस्कृत, dictionary, devanagari, convenience, language

;; This file is not part of GNU Emacs

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; This package uses:
;; Sends requests to https://ambuda.org/ for dictionary definitions and
;; https://dharmamitra.org/ for optional grammar analysis.  It optionally
;; uses the google-translate package for translations.
;; Add Vedic characters to devanagari-inscript
;;
;;; Code:


(require 'cl-lib)
(require 'browse-url)
(require 'button)
(require 'dom)
(require 'json)
(require 'thingatpt)
(require 'url-http)
(require 'url-parse)
(require 'url-util)
(require 'seq)
(require 'transient)
(require 'custom)
(require 'subr-x)
(require 'ucs-normalize)

(defvar samskritam-mode nil
  "Toggle `samskritam-mode'.")

(defvar samskritam-mode-map)

(defvar samskritam--bound-keymap-prefix nil
  "Prefix currently installed in `samskritam-mode-map'.")


(defgroup samskritam nil
  "Provide functions for word definitions, translation, navigation, and input."
  :group 'convenience)

(defun samskritam--set-keymap-prefix (symbol value)
  "Set SYMBOL to key sequence VALUE and refresh the minor-mode map."
  (unless (and (stringp value) (not (string-empty-p value)))
    (error "Samskritam keymap prefix must be a non-empty string"))
  (condition-case err
      (kbd value)
    (error
     (error "Invalid Samskritam keymap prefix %S: %s"
            value (error-message-string err))))
  (set-default symbol value)
  (when (boundp 'samskritam-mode-map)
    (when samskritam--bound-keymap-prefix
      (define-key samskritam-mode-map
                  (kbd samskritam--bound-keymap-prefix) nil))
    (define-key samskritam-mode-map (kbd value) #'samskritam)
    (setq samskritam--bound-keymap-prefix value)))

(defcustom samskritam-keymap-prefix "C-c C-s"
  "The prefix for `samskritam-mode' key bindings."
  :type 'string
  :set #'samskritam--set-keymap-prefix
  :group 'samskritam)

(defcustom samskritam-mode-line '(:eval (propertize " SKT" 'face 'mode-line-emphasis))
  "String to show in the mode-line of Samskritam.
Setting this to nil removes it from the mode-line."
  :group 'samskritam
  :type '(choice (const :tag "Off" nil)
                 (sexp :tag "Mode-line construct")))

(defcustom samskritam-default-dictionary "MW"
  "The default dictionary to use."
  :type '(choice (const "MW")
                 (const "Apte")
                 (const "Apte-Kosh")
                 (const "Shabdasagara")
                 (const "Vacaspatyam")
                 (const "Shabdarthakausubha")
                 (const "Amarakosha"))
  :group 'samskritam)

(defcustom samskritam-network-timeout 15
  "Maximum number of seconds to wait for an Ambuda response."
  :type 'integer
  :group 'samskritam)

(defcustom samskritam-translation-language "en"
  "Language code to use for translations to and from Sanskrit.
The value must be a language code understood by google-translate, such
as `en' for English or `ne' for Nepali."
  :type 'string
  :group 'samskritam)

(defcustom samskritam-dharmamitra-endpoint
  "https://dharmamitra.org/api-tagging/tagging-parsed/"
  "DharmaMitra endpoint used for Sanskrit grammar analysis."
  :type 'string
  :group 'samskritam)

(defcustom samskritam-dharmamitra-grammar-style "western"
  "Grammar terminology requested from DharmaMitra.
Choose `western' for terms such as nominative and singular, or `indic'
for traditional Indian grammatical terminology."
  :type '(choice (const "western")
                 (const "indic"))
  :group 'samskritam)

(defcustom samskritam-dharmamitra-timeout 30
  "Maximum number of seconds to wait for a DharmaMitra response."
  :type 'integer
  :group 'samskritam)

(defcustom samskritam-dharmamitra-confirm-before-send t
  "Whether to confirm before first sending text to DharmaMitra.
Confirmation is requested once per Emacs session.  Customize this to nil
to send analysis requests without prompting."
  :type 'boolean
  :group 'samskritam)

(defcustom samskritam-dharmamitra-max-characters 2000
  "Maximum number of characters accepted for one grammar request.
Set this to nil to disable the limit."
  :type '(choice (const :tag "No limit" nil)
                 integer)
  :group 'samskritam)





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;; Dictionary ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar samskritam-last-dictionary-buffer nil
  "The last dictionary buffer that was active.")

(defvar samskritam-original-window nil
  "The original window before switching to dictionary buffer.")

(defvar samskritam-original-buffer nil
  "The original buffer before switching to dictionary buffer.")

(defvar samskritam-original-position nil
  "The original position in the buffer before switching to dictionary buffer.")

(defvar samskritam-dictionary-window nil
  "The window created for the dictionary buffer.")

(defvar samskritam--current-word nil
  "The current word being processed in the transient.")

(defun samskritam--capture-original-context ()
  "Capture the original context (buffer, position, window) for restoration."
  (setq samskritam-original-buffer (current-buffer))
  (setq samskritam-original-position (point))
  (setq samskritam-original-window (selected-window)))

;; Delimiter formatting for word sections inside dictionary buffers
(defconst samskritam--delimiter-prefix "## "
  "Prefix used to mark the start of a word definition block.")

(defconst samskritam--delimiter-regex
  (concat "^" (regexp-quote samskritam--delimiter-prefix) "\\s-*\\(.*\\)\\s-*$")
  "Regex that matches a delimiter line.  Group 1 is the trimmed word.")

(defvar samskritam-ambuda-dict-choices '(
			      ("Apte" . "apte")
			      ("Apte-Kosh" . "apte-sh")
			      ("MW" . "mw")
			      ("Shabdasagara" . "shabdasagara")
			      ("Vacaspatyam" . "vacaspatyam")
			      ("Shabdarthakausubha" . "shabdartha-kaustubha")
			      ("Amarakosha" . "amara"))
  "Dictionaries in Ambuda.org to crawl from.")


(declare-function pdf-view-active-region-text "ext:pdf-view")
(declare-function google-translate-translate "google-translate-core-ui"
                  (source-language target-language text
                                   &optional output-destination))
(defvar google-translate-supported-languages-alist)

(defun samskritam--get-word-at-point ()
  "Get word at point, considering pdf-view-mode and region."
  (cond
   ((eq major-mode 'pdf-view-mode)
    (car (pdf-view-active-region-text)))
   ((use-region-p)
    (buffer-substring-no-properties
     (region-beginning)
     (region-end)))
   (t
    (let ((w (thing-at-point 'word)))
      (when w
        (substring-no-properties w))))))

(defun samskritam--get-word-from-user ()
  "Prompt user for a word to look up."
  (read-string "Enter word to look up: "))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;; Translation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun samskritam--ensure-google-translate ()
  "Load the optional google-translate integration or signal a user error."
  (unless (require 'google-translate nil t)
    (user-error
     "Translation requires google-translate; install that package from MELPA"))
  (unless (fboundp 'google-translate-translate)
    (user-error "Installed google-translate does not provide its translation API"))
  ;; google-translate can translate language code "sa", but its UI table does
  ;; not currently include a display name for it.
  (when (boundp 'google-translate-supported-languages-alist)
    (add-to-list 'google-translate-supported-languages-alist
                 '("Sanskrit" . "sa"))))

(defun samskritam--translation-text ()
  "Return text at point or prompt for text to translate."
  (or (samskritam--get-word-at-point)
      (read-string "Text to translate: ")))

(defun samskritam--translate (source-language target-language text)
  "Translate TEXT from SOURCE-LANGUAGE to TARGET-LANGUAGE."
  (unless (and (stringp source-language)
               (stringp target-language))
    (user-error "Translation language codes must be strings"))
  (setq source-language (string-trim source-language)
        target-language (string-trim target-language))
  (when (or (string-empty-p source-language)
            (string-empty-p target-language))
    (user-error "Customize `samskritam-translation-language' first"))
  (unless (stringp text)
    (user-error "No text to translate"))
  (setq text (string-trim text))
  (when (string-empty-p text)
    (user-error "No text to translate"))
  (samskritam--ensure-google-translate)
  (google-translate-translate source-language target-language text))

;;;###autoload
(defun samskritam-translate-from-sanskrit (&optional text)
  "Translate Sanskrit TEXT into `samskritam-translation-language'.
Interactively, use the active region or word at point, prompting when
neither is available."
  (interactive)
  (samskritam--translate "sa" samskritam-translation-language
                         (or text (samskritam--translation-text))))

;;;###autoload
(defun samskritam-translate-to-sanskrit (&optional text)
  "Translate TEXT from `samskritam-translation-language' into Sanskrit.
Interactively, use the active region or word at point, prompting when
neither is available."
  (interactive)
  (samskritam--translate samskritam-translation-language "sa"
                         (or text (samskritam--translation-text))))

(defun samskritam--translate-current-from-sanskrit ()
  "Translate the transient's current word from Sanskrit."
  (interactive)
  (samskritam-translate-from-sanskrit samskritam--current-word))

(defun samskritam--translate-current-to-sanskrit ()
  "Translate the transient's current word into Sanskrit."
  (interactive)
  (samskritam-translate-to-sanskrit samskritam--current-word))

(defun samskritam--show-dictionary-buffer (dict-name)
  "Show the buffer for DICT-NAME dictionary."
  (let ((buffer-name (concat "*" dict-name "*")))
    (if (get-buffer buffer-name)
        (let ((buffer (get-buffer buffer-name)))
          (with-current-buffer buffer
            ;; Ensure we're in dictionary mode
            (unless (eq major-mode 'samskritam-dictionary-mode)
              (samskritam-dictionary-mode))
            ;; Standardize delimiter formats
            (samskritam--standardize-delimiters))
          (if (and samskritam-dictionary-window
                   (window-live-p samskritam-dictionary-window)
                   (not (one-window-p)))
              (set-window-buffer samskritam-dictionary-window buffer)
            (let ((new-window (split-window-below)))
              (set-window-buffer new-window buffer)
              (setq samskritam-dictionary-window new-window)))
          (select-window samskritam-dictionary-window))
      (message "No buffer found for %s dictionary" dict-name))))

(defun samskritam--list-all-dictionary-buffers ()
  "List all available dictionary buffers."
  (interactive)
  (let* ((names (mapcar (lambda (entry) (concat "*" (car entry) "*"))
                        samskritam-ambuda-dict-choices))
         (buffers (cl-remove-if-not
                   (lambda (buf)
                     (member (buffer-name buf) names))
                   (buffer-list))))
    (if buffers
        (switch-to-buffer (car buffers))
      (message "No dictionary buffers found"))))

(defun samskritam--jump-to-last-dict-buffer ()
  "Switch to the last active dictionary buffer.
Return non-nil on success."
  (if (and samskritam-last-dictionary-buffer (buffer-live-p samskritam-last-dictionary-buffer))
      (progn
        (switch-to-buffer samskritam-last-dictionary-buffer)
        t)
    (message "No dictionary buffer active.")
    nil))

;;;###autoload
(defun samskritam-next-definition ()
  "Jump to the next word definition in the current/last dictionary buffer."
  (interactive)
  (let ((pos (point)))
    ;; If we're currently at a delimiter, move past it first
    (when (looking-at samskritam--delimiter-regex)
      (forward-line))
    (if (re-search-forward samskritam--delimiter-regex nil t)
        (progn
          (beginning-of-line)
          (message "Next definition: %s" (match-string 0)))
      (goto-char pos)
      (message "No more definitions found"))))

;;;###autoload
(defun samskritam-previous-definition ()
  "Jump to the previous word definition in the current/last dictionary buffer."
  (interactive)
  (let ((pos (point)))
    (if (re-search-backward samskritam--delimiter-regex nil t)
        (progn
          (beginning-of-line)
          (message "Previous definition: %s" (match-string 0)))
      (goto-char pos)
      (message "No previous definitions found"))))

(defun samskritam--dom-inner-text (node)
  "Return the text contained in DOM NODE across supported Emacs versions."
  (funcall (if (fboundp 'dom-inner-text) 'dom-inner-text 'dom-texts)
           node))

(defun samskritam--ambuda-response-text ()
  "Return dictionary result text from the current Ambuda HTML buffer."
  (goto-char (point-min))
  (when (if (and (boundp 'url-http-end-of-headers)
                 url-http-end-of-headers)
            (progn (goto-char url-http-end-of-headers) t)
          (re-search-forward "\r?\n\r?\n" nil t))
    (let* ((dom (libxml-parse-html-region (point) (point-max)))
           (response (dom-by-id dom "dict--response"))
           (items (and response (dom-by-tag response 'li)))
           (lines (mapcar
                   (lambda (item)
                     (string-trim
                      (replace-regexp-in-string
                       "[[:space:]\n]+" " "
                       (samskritam--dom-inner-text item))))
                   items)))
      (when response
        (string-join
         (mapcar (lambda (line) (concat "• " line))
                 (seq-filter (lambda (line) (not (string-empty-p line))) lines))
         "\n")))))

(defun samskritam--fetch-definition (word dict-name)
  "Fetch definition for WORD from DICT-NAME and return the buffer.
This function does NOT handle window display."
  (let* ((dict-code (alist-get dict-name samskritam-ambuda-dict-choices nil nil #'string=))
         (buffer-name (concat "*" dict-name "*"))
         (created-buffer (not (get-buffer buffer-name)))
         (url (format "https://ambuda.org/tools/dictionaries/%s/%s"
                      dict-code
                      (url-hexify-string word))))
    (if (not dict-code)
        (progn
          (message "Invalid dictionary: %s" dict-name)
          nil) ; Return nil on failure
      (let ((buffer (get-buffer-create buffer-name))
            success)
        (with-current-buffer buffer
          (unless (eq major-mode 'samskritam-dictionary-mode)
            (samskritam-dictionary-mode))
          ;; Standardize any legacy delimiters to the new format first
          (samskritam--standardize-delimiters)
          (goto-char (point-min))
          ;; Only fetch if definition isn't already in the buffer.
          (if (re-search-forward
               (format "^%s%s$"
                       (regexp-quote samskritam--delimiter-prefix)
                       (regexp-quote word))
               nil t)
              (setq success t)
            (message "Fetching definition for '%s'..." word)
            ;; This block prevents the web request from splitting the window
            (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
                   (pop-up-windows nil)
                   (tbuf (url-retrieve-synchronously
                          url t t samskritam-network-timeout)))
              (if (not tbuf)
                  (message "Could not fetch definition for '%s'" word)
                (unwind-protect
                    (with-current-buffer tbuf
                      (let ((definition (samskritam--ambuda-response-text)))
                        (if (and definition (not (string-empty-p definition)))
                            (progn
                              (with-current-buffer buffer
                                (goto-char (point-max))
                                (unless (bolp) (insert "\n"))
                                (insert (format "\n%s%s\n%s\n"
                                                samskritam--delimiter-prefix
                                                word
                                                definition))
                                (goto-char (point-max)))
                              (setq success t)
                              (message "Fetched definition for '%s'" word))
                          (message "Could not parse definition for '%s'" word))))
                  (when (buffer-live-p tbuf)
                    (kill-buffer tbuf)))))))
        (if success
            (progn
              (setq samskritam-last-dictionary-buffer buffer)
              buffer)
          (when (and created-buffer
                     (buffer-live-p buffer)
                     (zerop (buffer-size buffer)))
            (kill-buffer buffer))
          nil)))))


;;;###autoload
(defun samskritam-define-word-at-point (prefix)
  "Fetch and display definition for the word at point.
With PREFIX (for example, `C-u`), prompt for a dictionary to use."
  (interactive "P")
  (samskritam--capture-original-context)
  (let ((word (samskritam--get-word-at-point)))
    (if word
        (let* ((dict-name (if prefix
                             (completing-read
                              "Dictionary: "
                              (mapcar #'car samskritam-ambuda-dict-choices)
                              nil ; predicate
                              t   ; require-match
                              nil ; initial-input
                              nil ; history
                              samskritam-default-dictionary)
                           samskritam-default-dictionary)))
          (if (and dict-name (not (string-empty-p dict-name)))
              (let ((dict-buffer (samskritam--fetch-definition word dict-name)))
                (samskritam--display-dictionary-buffer dict-buffer))
            (message "No dictionary selected or operation cancelled.")))
      (message "No word at point."))))

;;;###autoload
(defun samskritam-define-word-at-point-choice ()
  "Fetch definition for the word at point with dictionary choice."
  (interactive)
  (samskritam--capture-original-context)
  (let ((word (samskritam--get-word-at-point)))
    (if word
        (samskritam-transient word)
      (message "No word at point."))))

(defun samskritam--lookup-all-dictionaries ()
  "Look up current word in all available dictionaries."
  (interactive)
  (if samskritam--current-word
      (progn
        (dolist (dict-pair samskritam-ambuda-dict-choices)
          (let ((dict-name (car dict-pair)))
            (condition-case err
                (samskritam--fetch-definition samskritam--current-word dict-name)
              (error (message "Error looking up in %s: %s" dict-name (error-message-string err))))))
        (let ((mw-buffer (get-buffer "*MW*")))
          (if (and mw-buffer (> (buffer-size mw-buffer) 0))
              (progn
                (setq samskritam-last-dictionary-buffer mw-buffer)
                (samskritam--display-dictionary-buffer mw-buffer)
                (message "Looked up '%s' in all dictionaries, showing MW buffer" samskritam--current-word))
            (message "MW buffer not found or empty after population"))))
    (message "No word selected")))


(defun samskritam--enter-word-action ()
  "Enter a word and open the dictionary transient."
  (interactive)
  (samskritam--capture-original-context)
  (let ((entered-word (samskritam--get-word-from-user)))
    (if (not (string-empty-p entered-word))
        (samskritam-transient entered-word)
      (message "No word entered."))))



(defun samskritam--toggle-input-method ()
  "Toggle Devanagari input method."
  (interactive)
  (samskritam-toggle-alternative-input-method "devanagari-inscript"))

(defun samskritam--jump-to-word-definition (word)
  "Jump to the definition of WORD in the current dictionary buffer."
  (interactive "sEnter word to jump to: ")
  (goto-char (point-min))
  (if (re-search-forward (format "^%s%s$" (regexp-quote samskritam--delimiter-prefix) (regexp-quote word)) nil t)
      (progn
        (beginning-of-line)
        (message "Found definition for '%s'" word))
    (message "Definition for '%s' not found in current buffer" word)))

(defun samskritam--jump-to-word-definition-complete ()
  "Jump to a word definition using completion from words in the current buffer."
  (interactive)
  (let ((words (samskritam--extract-words-from-buffer)))
    (if words
        (let ((selected-word (completing-read "Jump to word: " words nil t)))
          (if (not (string-empty-p selected-word))
              (samskritam--jump-to-word-definition selected-word)
            (message "No word selected")))
      (message "No word definitions found in current buffer"))))

(defun samskritam--jump-to-word-definition-complete-annotated ()
  "Jump to a word definition using completion from words in the current buffer."
  (interactive)
  (samskritam--jump-to-word-definition-complete))

(defun samskritam--quit-dictionary-buffer ()
  "Close the current dictionary buffer window.
Return to the original buffer and position."
  (interactive)
  (if (derived-mode-p 'samskritam-dictionary-mode)
      (progn
        (when (and samskritam-dictionary-window
                   (window-live-p samskritam-dictionary-window)
                   (not (one-window-p)))
          (delete-window samskritam-dictionary-window))
        (setq samskritam-dictionary-window nil)
        (when (and samskritam-original-window
                   (window-live-p samskritam-original-window))
          (select-window samskritam-original-window))
        (when (and samskritam-original-buffer
                   (buffer-live-p samskritam-original-buffer))
          (switch-to-buffer samskritam-original-buffer)
          (when samskritam-original-position
            (goto-char samskritam-original-position))))
    (message "Not in a dictionary buffer")))

(defun samskritam--extract-words-from-buffer ()
  "Extract all word definitions from the current buffer."
  (let ((words '()))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward samskritam--delimiter-regex nil t)
        (let ((word (string-trim (match-string 1))))
          (when (and word (not (string-empty-p word)))
            (push word words)))))
    (reverse words)))

;;;###autoload
(transient-define-prefix samskritam-navigation-transient ()
  "Navigation transient for dictionary buffers."
  [:description (lambda () (format "Navigation - Definitions: %d"
                                   (length (samskritam--extract-words-from-buffer))))
   :transient-suffix 'transient--do-stay]
  ["Navigation"
   ("n" "Next Definition" samskritam-next-definition :transient t)
   ("p" "Previous Definition" samskritam-previous-definition :transient t)
   ("j" "Jump to word (completion)" samskritam--jump-to-word-definition-complete-annotated :transient t)
   ("f" "Fold all" samskritam-fold-all-definitions :transient t)
   ("u" "Unfold all" samskritam-unfold-all-definitions :transient t)
   ("t" "Toggle current" samskritam-toggle-definition-folding :transient t)
   ("q" "Quit" transient-quit-one :transient t)]
  )

;;;###autoload
(defun samskritam-fold-all-definitions ()
  "Fold all word definitions in the current dictionary buffer."
  (interactive)
  (samskritam-unfold-all-definitions)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward samskritam--delimiter-regex nil t)
      (let* ((delimiter-end (match-end 0))
             (content-start (save-excursion (goto-char delimiter-end) (forward-line 1) (point)))
             (content-end (save-excursion
                            (goto-char content-start)
                            (if (re-search-forward samskritam--delimiter-regex nil t)
                                (match-beginning 0)
                              (point-max)))))
        (when (> content-end content-start)
          (let ((overlay (make-overlay content-start content-end)))
            (overlay-put overlay 'samskritam-fold t)
            (overlay-put overlay 'invisible 'samskritam-fold)
            (overlay-put overlay 'evaporate t)
            (overlay-put overlay 'face '(:foreground "gray50"))))))))

;;;###autoload
(defun samskritam-unfold-all-definitions ()
  "Unfold all word definitions in the current dictionary buffer."
  (interactive)
  (remove-overlays (point-min) (point-max) 'samskritam-fold t))

;;;###autoload
(defun samskritam-toggle-definition-folding ()
  "Toggle folding of the current word definition."
  (interactive)
  (save-excursion
    (let ((is-on-delimiter (progn (beginning-of-line) (looking-at samskritam--delimiter-regex))))
      (if (or is-on-delimiter (re-search-backward samskritam--delimiter-regex nil t))
          (let* ((delimiter-end (match-end 0))
                 (content-start (save-excursion (goto-char delimiter-end) (forward-line 1) (point)))
                 (content-end (save-excursion
                                (goto-char content-start)
                                (if (re-search-forward samskritam--delimiter-regex nil t)
                                    (match-beginning 0)
                                  (point-max))))
                 (overlays
                  (seq-filter
                   (lambda (overlay)
                     (overlay-get overlay 'samskritam-fold))
                   (overlays-in content-start content-end))))
            (if overlays
                (mapc #'delete-overlay overlays)
              (let ((overlay (make-overlay content-start content-end)))
                (overlay-put overlay 'samskritam-fold t)
                (overlay-put overlay 'invisible 'samskritam-fold)
                (overlay-put overlay 'evaporate t)
                (overlay-put overlay 'face '(:foreground "gray50")))))
        (message "Not within a definition section.")))))

;; Define a special mode for dictionary buffers (like magit-log-mode)
(define-derived-mode samskritam-dictionary-mode fundamental-mode "Samskritam-Dict"
  "Major mode for Samskritam dictionary buffers."
  :group 'samskritam
  ;; Ensure our folding overlays become invisible in this buffer
  (add-to-invisibility-spec 'samskritam-fold)
  (setq-local header-line-format
              '(:eval
                (let* ((buffer-name (buffer-name))
                       (dict-name (replace-regexp-in-string "\\*" "" buffer-name)))
                  (propertize
                   (format " %s via Ambuda (ambuda.org) | [n]ext [p]rev | [j]ump | [f]old [u]nfold [t]oggle | [s]how menu | [q]uit"
                           dict-name)
                   'face 'header-line)))))

;; Key bindings for dictionary mode
(define-key samskritam-dictionary-mode-map (kbd "n") 'samskritam-next-definition)
(define-key samskritam-dictionary-mode-map (kbd "p") 'samskritam-previous-definition)
(define-key samskritam-dictionary-mode-map (kbd "j") 'samskritam--jump-to-word-definition-complete-annotated)
(define-key samskritam-dictionary-mode-map (kbd "f") 'samskritam-fold-all-definitions)
(define-key samskritam-dictionary-mode-map (kbd "u") 'samskritam-unfold-all-definitions)
(define-key samskritam-dictionary-mode-map (kbd "t") 'samskritam-toggle-definition-folding)
(define-key samskritam-dictionary-mode-map (kbd "s") 'samskritam)
(define-key samskritam-dictionary-mode-map (kbd "q") 'samskritam--quit-dictionary-buffer)
(define-key samskritam-dictionary-mode-map (kbd "?") (lambda () (interactive)
                                                         (message "Nav keys: n/p (next/prev), j (jump), f/u (fold/unfold), t (toggle), s (menu), q (quit)")))

;; Helper function to set up dictionary buffer keymap (for backward compatibility)
(defun samskritam--setup-dictionary-keymap ()
  "Set up local key bindings for dictionary buffers."
  (samskritam-dictionary-mode))

;; Helper function to standardize delimiter formats
(defun samskritam--standardize-delimiters ()
  "Standardize delimiter formats in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((converted 0))
      (while (re-search-forward "^;;;;;;;;;;;;\n;;; \\([^;]*\\)\n;;;;;;;;;;;;$" nil t)
        (let ((word (string-trim (match-string 1))))
          (replace-match (concat samskritam--delimiter-prefix word) t t)
          (setq converted (1+ converted))))
      (goto-char (point-min))
      (while (re-search-forward
              "^;;;;;;;;;;;;;;; \\([^;]*\\) ;;;;;;;;;;;;;;;$" nil t)
        (let ((word (string-trim (match-string 1))))
          (replace-match (concat samskritam--delimiter-prefix word) t t)
          (setq converted (1+ converted))))
      (when (> converted 0)
        (message "Standardized %d old-format delimiters" converted)))))

;; Dictionary buffer keymap for navigation
(defvar samskritam-dictionary-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") 'samskritam-next-definition)
    (define-key map (kbd "p") 'samskritam-previous-definition)
    (define-key map (kbd "j") 'samskritam--jump-to-word-definition)
    (define-key map (kbd "f") 'samskritam-fold-all-definitions)
    (define-key map (kbd "u") 'samskritam-unfold-all-definitions)
    (define-key map (kbd "t") 'samskritam-toggle-definition-folding)
    (define-key map (kbd "SPC") 'samskritam-next-definition)
    (define-key map (kbd "DEL") 'samskritam-previous-definition)
    (define-key map (kbd "?") (lambda () (interactive)
                                 (message "Navigation keys: n/p (next/prev), j (jump), f/u (fold/unfold), t (toggle), SPC/DEL (next/prev)")))
    map)
  "Keymap for dictionary buffers with navigation shortcuts.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;; Grammar Analysis ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defconst samskritam--devanagari-independent-vowels
  '((?अ . "a") (?आ . "ā") (?इ . "i") (?ई . "ī")
    (?उ . "u") (?ऊ . "ū") (?ऋ . "ṛ") (?ॠ . "ṝ")
    (?ऌ . "ḷ") (?ॡ . "ḹ") (?ए . "e") (?ऐ . "ai")
    (?ओ . "o") (?औ . "au"))
  "Devanagari independent vowels and their IAST equivalents.")

(defconst samskritam--devanagari-vowel-signs
  '((?ा . "ā") (?ि . "i") (?ी . "ī") (?ु . "u")
    (?ू . "ū") (?ृ . "ṛ") (?ॄ . "ṝ") (?ॢ . "ḷ")
    (?ॣ . "ḹ") (?े . "e") (?ै . "ai") (?ो . "o")
    (?ौ . "au"))
  "Devanagari vowel signs and their IAST equivalents.")

(defconst samskritam--devanagari-consonants
  '((?क . "k") (?ख . "kh") (?ग . "g") (?घ . "gh") (?ङ . "ṅ")
    (?च . "c") (?छ . "ch") (?ज . "j") (?झ . "jh") (?ञ . "ñ")
    (?ट . "ṭ") (?ठ . "ṭh") (?ड . "ḍ") (?ढ . "ḍh") (?ण . "ṇ")
    (?त . "t") (?थ . "th") (?द . "d") (?ध . "dh") (?न . "n")
    (?प . "p") (?फ . "ph") (?ब . "b") (?भ . "bh") (?म . "m")
    (?य . "y") (?र . "r") (?ल . "l") (?ळ . "ḻ") (?ऴ . "ḻh") (?व . "v")
    (?श . "ś") (?ष . "ṣ") (?स . "s") (?ह . "h")
    (?क़ . "q") (?ख़ . "ḵh") (?ग़ . "ġ") (?ज़ . "z")
    (?ड़ . "ṛ") (?ढ़ . "ṛh") (?फ़ . "f") (?य़ . "ẏ"))
  "Devanagari consonants and their IAST equivalents.")

(defconst samskritam--devanagari-other-signs
  '((?ं . "ṃ") (?ः . "ḥ") (?ँ . "m̐") (?ऽ . "’")
    (?। . ".") (?॥ . "..") (?ॐ . "oṃ")
    (?० . "0") (?१ . "1") (?२ . "2") (?३ . "3") (?४ . "4")
    (?५ . "5") (?६ . "6") (?७ . "7") (?८ . "8") (?९ . "9"))
  "Other Devanagari signs and their Roman equivalents.")

(defconst samskritam--iast-vowels
  '(("ai" "ऐ" "ै") ("au" "औ" "ौ")
    ("ā" "आ" "ा") ("ī" "ई" "ी") ("ū" "ऊ" "ू")
    ("ṝ" "ॠ" "ॄ") ("ḹ" "ॡ" "ॣ")
    ("a" "अ" "") ("i" "इ" "ि") ("u" "उ" "ु")
    ("ṛ" "ऋ" "ृ") ("ḷ" "ऌ" "ॢ")
    ("e" "ए" "े") ("o" "ओ" "ो"))
  "IAST vowels with independent and dependent Devanagari forms.")

(defconst samskritam--iast-consonants
  '(("ṭh" . "ठ") ("ḍh" . "ढ") ("ḻh" . "ऴ")
    ("kh" . "ख") ("gh" . "घ") ("ch" . "छ") ("jh" . "झ")
    ("th" . "थ") ("dh" . "ध") ("ph" . "फ") ("bh" . "भ")
    ("k" . "क") ("g" . "ग") ("ṅ" . "ङ")
    ("c" . "च") ("j" . "ज") ("ñ" . "ञ")
    ("ṭ" . "ट") ("ḍ" . "ड") ("ṇ" . "ण")
    ("t" . "त") ("d" . "द") ("n" . "न")
    ("p" . "प") ("b" . "ब") ("m" . "म")
    ("y" . "य") ("r" . "र") ("l" . "ल") ("ḻ" . "ळ") ("v" . "व")
    ("ś" . "श") ("ṣ" . "ष") ("s" . "स") ("h" . "ह"))
  "IAST consonants and their Devanagari forms, longest first.")

(defun samskritam--devanagari-p (text)
  "Return non-nil when TEXT contains a Devanagari character."
  (and (stringp text) (string-match-p "[ऀ-ॿ]" text)))

(defun samskritam--devanagari-to-iast (text)
  "Transliterate Devanagari TEXT to IAST for DharmaMitra."
  (let (chunks pending-consonant)
    (dolist (character (string-to-list text))
      (let ((consonant (alist-get character
                                  samskritam--devanagari-consonants))
            (vowel (alist-get character
                              samskritam--devanagari-independent-vowels))
            (vowel-sign (alist-get character
                                   samskritam--devanagari-vowel-signs))
            (other (alist-get character samskritam--devanagari-other-signs)))
        (cond
         (consonant
          (when pending-consonant
            (push "a" chunks))
          (push consonant chunks)
          (setq pending-consonant t))
         (vowel-sign
          (push vowel-sign chunks)
          (setq pending-consonant nil))
         ((eq character ?्)
          (setq pending-consonant nil))
         ((eq character ?़)
          ;; Precomposed nukta consonants are handled above.  Keep a
          ;; decomposed nukta from introducing an inherent vowel.
          nil)
         (vowel
          (when pending-consonant
            (push "a" chunks))
          (push vowel chunks)
          (setq pending-consonant nil))
         (other
          (when pending-consonant
            (push "a" chunks)
            (setq pending-consonant nil))
          (push other chunks))
         (t
          (when pending-consonant
            (push "a" chunks)
            (setq pending-consonant nil))
          (push (char-to-string character) chunks)))))
    (when pending-consonant
      (push "a" chunks))
    (apply #'concat (nreverse chunks))))

(defun samskritam--iast-unit-at (text position table)
  "Return the entry in TABLE matching TEXT at POSITION."
  (let ((text-len (length text)))
    (seq-find
     (lambda (entry)
       (let* ((unit (car entry))
              (end (+ position (length unit))))
         (and (<= end text-len)
              (eq t (compare-strings unit 0 nil text position end)))))
     table)))

(defun samskritam--iast-to-devanagari (text)
  "Transliterate IAST TEXT to Devanagari."
  (setq text (downcase (ucs-normalize-NFC-string text)))
  (let ((position 0)
        (text-len (length text))
        chunks
        pending-consonant)
    (while (< position text-len)
      (let* ((candrabindu-p
              (and (<= (+ position 2) text-len)
                   (eq t (compare-strings "m̐" 0 nil text
                                          position (+ position 2)))))
             (vowel (samskritam--iast-unit-at
                     text position samskritam--iast-vowels))
             (consonant (unless candrabindu-p
                          (samskritam--iast-unit-at
                           text position samskritam--iast-consonants))))
        (cond
         (vowel
          (push (if pending-consonant
                    (nth 2 vowel)
                  (nth 1 vowel))
                chunks)
          (setq pending-consonant nil
                position (+ position (length (car vowel)))))
         (consonant
          (when pending-consonant
            (push "्" chunks))
          (push (cdr consonant) chunks)
          (setq pending-consonant t
                position (+ position (length (car consonant)))))
         (candrabindu-p
          (when pending-consonant
            (push "्" chunks)
            (setq pending-consonant nil))
          (push "ँ" chunks)
          (setq position (+ position 2)))
         ((memq (aref text position) '(?ṃ ?ṁ))
          (when pending-consonant
            (push "्" chunks)
            (setq pending-consonant nil))
          (push "ं" chunks)
          (setq position (1+ position)))
         ((eq (aref text position) ?ḥ)
          (when pending-consonant
            (push "्" chunks)
            (setq pending-consonant nil))
          (push "ः" chunks)
          (setq position (1+ position)))
         ((memq (aref text position) '(?' ?’))
          (when pending-consonant
            (push "्" chunks)
            (setq pending-consonant nil))
          (push "ऽ" chunks)
          (setq position (1+ position)))
         (t
          (when pending-consonant
            (push "्" chunks)
            (setq pending-consonant nil))
          (push (char-to-string (aref text position)) chunks)
          (setq position (1+ position))))))
    (when pending-consonant
      (push "्" chunks))
    (apply #'concat (nreverse chunks))))

(defface samskritam-analysis-form-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face used for analyzed Sanskrit forms."
  :group 'samskritam)

(defface samskritam-analysis-lemma-face
  '((t :inherit font-lock-keyword-face))
  "Face used for lemmas in grammar analysis buffers."
  :group 'samskritam)

(defface samskritam-analysis-tag-face
  '((t :inherit font-lock-type-face))
  "Face used for grammatical tags in analysis buffers."
  :group 'samskritam)

(defvar samskritam--dharmamitra-session-approved nil
  "Non-nil after the user approves DharmaMitra requests this session.")

(defvar samskritam--analysis-cache (make-hash-table :test #'equal)
  "Session cache of normalized DharmaMitra grammar responses.")

(defvar-local samskritam-analysis-source-text nil
  "Source text represented by the current grammar analysis buffer.")

(defvar-local samskritam-analysis-source-marker nil
  "Marker pointing to the source of the current grammar analysis.")

(defvar-local samskritam-analysis-data nil
  "Normalized response displayed in the current grammar analysis buffer.")

(defvar-local samskritam--analysis-cache-key nil
  "Cache key for the current grammar analysis request.")

(defvar-local samskritam--analysis-request-buffer nil
  "Live URL retrieval buffer for the current grammar request.")

(defvar-local samskritam--analysis-request-id nil
  "Unique token identifying the in-flight grammar request.")

(defvar-local samskritam--analysis-timeout-timer nil
  "Timeout timer for the current grammar request.")

(defun samskritam--analysis-cache-key (text)
  "Return the cache key for analysis of TEXT."
  (list samskritam-dharmamitra-endpoint
        samskritam-dharmamitra-grammar-style
        text))

(defun samskritam--sentence-at-point ()
  "Return the sentence around point, recognizing Sanskrit punctuation."
  (let ((origin (point)) start end)
    (save-excursion
      (cond
       ((and (> origin (point-min))
             (memq (char-before origin) '(?. ?! ?? ?। ?॥))
             (or (eolp) (looking-at-p "[ \t]*$")))
        (skip-chars-backward ".!?।॥")
        (setq origin (point)))
       ((and (> origin (point-min))
             (eq (char-before origin) ?।)
             (eq (char-after origin) ?।))
        (skip-chars-backward "।")
        (setq origin (point))))
      (goto-char origin)
      (setq start
            (progn
              (if (re-search-backward "[.!?।॥\n]" nil t)
                  (goto-char (match-end 0))
                (goto-char (point-min)))
              (skip-chars-forward " \t")
              (point)))
      (goto-char (max origin start))
      (setq end
            (if (re-search-forward "[.!?।॥\n]" nil t)
                (progn
                  (unless (eq (char-before) ?\n)
                    (skip-chars-forward ".!?।॥"))
                  (point))
              (point-max))))
    (let ((text (string-trim
                 (buffer-substring-no-properties start end))))
      (unless (or (string-empty-p text)
                  (string-match-p "\\`[.!?।॥[:space:]]*\\'" text))
        text))))

(defun samskritam--analysis-text-at-point ()
  "Return an active region, PDF selection, or sentence around point."
  (cond
   ((eq major-mode 'pdf-view-mode)
    (car (pdf-view-active-region-text)))
   ((use-region-p)
    (buffer-substring-no-properties (region-beginning) (region-end)))
   ((derived-mode-p 'samskritam-analysis-mode)
    nil)
   (t
    (samskritam--sentence-at-point))))

(defun samskritam--confirm-dharmamitra-request ()
  "Confirm external text submission to DharmaMitra when configured."
  (when (and samskritam-dharmamitra-confirm-before-send
             (not samskritam--dharmamitra-session-approved))
    (unless (yes-or-no-p
             "Send this Sanskrit text to dharmamitra.org for analysis? ")
      (user-error "DharmaMitra analysis canceled"))
    (setq samskritam--dharmamitra-session-approved t)))

(defun samskritam--normalize-dharmamitra-response (response &optional script)
  "Normalize a parsed DharmaMitra RESPONSE for Samskritam buffers.
When SCRIPT is `devanagari', transliterate forms and lemmas for display."
  (unless (and (listp response)
               (cl-every #'proper-list-p response))
    (error "DharmaMitra returned an unexpected response"))
  (let (sentences tokens notices)
    (dolist (sentence response)
      (unless (cl-every #'consp sentence)
        (error "DharmaMitra returned an unexpected response"))
      (let ((sentence-text (alist-get 'sentence sentence))
            (analysis (alist-get 'grammatical_analysis sentence))
            (notice (alist-get 'notice sentence)))
        (when (stringp sentence-text)
          (push sentence-text sentences))
        (when (and (stringp notice) (not (string-empty-p notice)))
          (push notice notices))
        (dolist (item analysis)
          (let ((api-form (or (alist-get 'unsandhied item) ""))
                (api-lemma (or (alist-get 'lemma item) ""))
                sources)
            (dolist (meaning (alist-get 'meanings item))
              (let ((source (alist-get 'source meaning))
                    (url (alist-get 'page_link meaning)))
                (when (or (and (stringp source) (not (string-empty-p source)))
                          (and (stringp url) (not (string-empty-p url))))
                  (push (list :source source :url url) sources))))
            (push (list :form
                        (if (eq script 'devanagari)
                            (samskritam--iast-to-devanagari api-form)
                          api-form)
                        :lemma
                        (if (eq script 'devanagari)
                            (samskritam--iast-to-devanagari api-lemma)
                          api-lemma)
                        :api-form api-form
                        :api-lemma api-lemma
                        :tag (or (alist-get 'tag item) "")
                        :sources (nreverse sources))
                  tokens)))))
    (unless tokens
      (error "DharmaMitra returned no grammatical analysis"))
    (list :sentences (nreverse sentences)
          :tokens (nreverse tokens)
          :notices (nreverse notices))))

(defun samskritam--join-analysis-forms (tokens property)
  "Join TOKENS using PROPERTY, without spaces after hyphenated forms."
  (let ((result "") previous-hyphen)
    (dolist (token tokens result)
      (let ((form (plist-get token property)))
        (unless (string-empty-p form)
          (unless (or (string-empty-p result) previous-hyphen)
            (setq result (concat result " ")))
          (setq result (concat result form)
                previous-hyphen (string-suffix-p "-" form)))))))

(defun samskritam--analysis-current-token ()
  "Return the token at point in a grammar analysis buffer."
  (or (get-text-property (point) 'samskritam-token)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'samskritam-token))
      (user-error "Move point to an analyzed token first")))

(defun samskritam--analysis-details-overlay ()
  "Return the token detail overlay at point."
  (or (get-text-property (point) 'samskritam-details-overlay)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'samskritam-details-overlay))))

(defun samskritam--analysis-button-action (button)
  "Toggle details associated with token BUTTON."
  (let ((overlay (button-get button 'samskritam-details-overlay)))
    (when (overlayp overlay)
      (overlay-put overlay 'invisible
                   (unless (overlay-get overlay 'invisible)
                     'samskritam-analysis-detail)))))

(defun samskritam-analysis-toggle-details ()
  "Toggle grammatical details for the token at point."
  (interactive)
  (let ((overlay (samskritam--analysis-details-overlay)))
    (unless (overlayp overlay)
      (user-error "Move point to an analyzed token first"))
    (overlay-put overlay 'invisible
                 (unless (overlay-get overlay 'invisible)
                   'samskritam-analysis-detail))))

(defun samskritam-analysis-next-token ()
  "Move point to the next analyzed token, wrapping at the end."
  (interactive)
  (forward-button 1 t t))

(defun samskritam-analysis-previous-token ()
  "Move point to the previous analyzed token, wrapping at the beginning."
  (interactive)
  (backward-button 1 t t))

(defun samskritam--analysis-current-lemma ()
  "Return the current token's lemma, or signal a user error."
  (let* ((token (samskritam--analysis-current-token))
         (lemma (plist-get token :lemma)))
    (when (or (not (stringp lemma)) (string-empty-p lemma))
      (user-error "DharmaMitra did not return a lemma for this token"))
    lemma))

(defun samskritam--analysis-lookup-token (dictionary &optional lemma)
  "Look up LEMMA (or the current token's lemma) in DICTIONARY."
  (let* ((raw-lemma (or lemma (samskritam--analysis-current-lemma)))
         (query (string-trim raw-lemma "-+" "-+")))
    (when (string-empty-p query)
      (user-error "DharmaMitra did not return a lemma for this token"))
    (samskritam--capture-original-context)
    (samskritam--display-dictionary-buffer
     (samskritam--fetch-definition query dictionary))))

(defun samskritam-analysis-lookup-lemma ()
  "Look up the current token's lemma in the default dictionary."
  (interactive)
  (samskritam--analysis-lookup-token samskritam-default-dictionary))

(defun samskritam-analysis-choose-dictionary ()
  "Choose a dictionary and look up the current token's lemma."
  (interactive)
  (let ((lemma (samskritam--analysis-current-lemma)))
    (samskritam--analysis-lookup-token
     (completing-read "Dictionary: "
                      (mapcar #'car samskritam-ambuda-dict-choices)
                      nil t nil nil samskritam-default-dictionary)
     lemma)))

(defun samskritam-analysis-translate-token ()
  "Translate the current analyzed token from Sanskrit."
  (interactive)
  (let* ((token (samskritam--analysis-current-token))
         (form (plist-get token :form)))
    (samskritam-translate-from-sanskrit form)))

(defun samskritam-analysis-translate-passage ()
  "Translate the complete passage represented by this analysis buffer."
  (interactive)
  (unless (and (stringp samskritam-analysis-source-text)
               (not (string-empty-p samskritam-analysis-source-text)))
    (user-error "No source passage to translate"))
  (samskritam-translate-from-sanskrit samskritam-analysis-source-text))

(defun samskritam-analysis-copy-lemma ()
  "Copy the current token's lemma to the kill ring."
  (interactive)
  (let ((lemma (samskritam--analysis-current-lemma)))
    (kill-new lemma)
    (message "Copied lemma: %s" lemma)))

(defun samskritam-analysis-open-source ()
  "Open a dictionary source associated with the current token."
  (interactive)
  (let* ((token (samskritam--analysis-current-token))
         (sources (seq-filter
                   (lambda (source)
                     (let ((url (plist-get source :url)))
                       (and (stringp url)
                            (string-match-p "\\`https?://" url))))
                   (plist-get token :sources))))
    (unless sources
      (user-error "No source link is available for this token"))
    (let* ((label-counts (make-hash-table :test #'equal))
           (raw-entries
            (mapcar
             (lambda (source)
               (let* ((name (plist-get source :source))
                      (url (plist-get source :url))
                      (label (if (and (stringp name)
                                      (not (string-empty-p name)))
                                 name
                               url)))
                 (puthash label (1+ (gethash label label-counts 0))
                          label-counts)
                 (cons label url)))
             sources))
           (choices
            (mapcar
             (lambda (entry)
               (let ((label (car entry))
                     (url (cdr entry)))
                 (cons (if (> (gethash label label-counts) 1)
                           (format "%s (%s)" label url)
                         label)
                       url)))
             raw-entries))
           (choice (if (= (length choices) 1)
                       (caar choices)
                     (completing-read "Open source: " choices nil t))))
      (browse-url (cdr (assoc choice choices))))))

(defun samskritam-analysis-back-to-source ()
  "Return to the source position for the current analysis."
  (interactive)
  (unless (and (markerp samskritam-analysis-source-marker)
               (marker-buffer samskritam-analysis-source-marker))
    (user-error "The source buffer is no longer available"))
  (let ((marker samskritam-analysis-source-marker))
    (pop-to-buffer (marker-buffer marker))
    (goto-char marker)))

(defun samskritam-analysis-quit ()
  "Quit the current grammar analysis window."
  (interactive)
  (quit-window))

(defun samskritam--render-analysis-loading (buffer text)
  "Prepare BUFFER to show that TEXT is being analyzed."
  (with-current-buffer buffer
    (setq samskritam-analysis-data nil)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (remove-overlays)
      (insert (propertize "Samskritam Grammar Analysis\n"
                          'face '(:height 1.2 :weight bold))
              "\n"
              (propertize "Analyzing with DharmaMitra…\n"
                          'face 'shadow)
              "\n"
              text
              "\n\nPress x to cancel the request."))))

(defun samskritam--render-analysis-error (buffer message)
  "Render analysis error MESSAGE in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq samskritam-analysis-data nil)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (remove-overlays)
        (insert (propertize "Samskritam Grammar Analysis\n"
                            'face '(:height 1.2 :weight bold))
                "\n"
                (propertize message 'face 'error)
                "\n\nPress g to retry or b to return to the source.")))))

(defun samskritam--render-analysis (buffer data)
  "Render normalized grammar DATA in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq samskritam-analysis-data data)
      (let* ((inhibit-read-only t)
             (tokens (plist-get data :tokens))
             (segmented (samskritam--join-analysis-forms tokens :form))
             (lemmatized (samskritam--join-analysis-forms tokens :lemma)))
        (erase-buffer)
        (remove-overlays)
        (insert (propertize "Samskritam Grammar Analysis\n"
                            'face '(:height 1.2 :weight bold))
                "Analysis generated by the DharmaMitra API.\n"
                "\n"
                (propertize "Original:   " 'face 'shadow)
                samskritam-analysis-source-text "\n"
                (propertize "Segmented:  " 'face 'shadow)
                segmented "\n"
                (propertize "Lemmatized: " 'face 'shadow)
                lemmatized "\n\n"
                (propertize
                 "DharmaMitra output is model-generated; verify critical readings.\n\n"
                 'face 'warning))
        (dolist (notice (plist-get data :notices))
          (insert (propertize (concat notice "\n\n") 'face 'warning)))
        (cl-loop
         for token in tokens
         for index from 1
         do
         (let* ((block-start (point))
                (form (plist-get token :form))
                (lemma (plist-get token :lemma))
                (tag (plist-get token :tag))
                (sources (delete-dups
                          (delq nil
                                (mapcar (lambda (source)
                                          (plist-get source :source))
                                        (plist-get token :sources)))))
                (button
                 (insert-text-button
                  (format "%2d  %s%s"
                          index
                          form
                          (if (or (string-empty-p lemma)
                                  (string= form lemma))
                              ""
                            (format "  →  %s" lemma)))
                  'face 'samskritam-analysis-form-face
                  'follow-link t
                  'help-echo "RET: toggle grammatical details"
                  'action #'samskritam--analysis-button-action))
                details-start details-end overlay)
           (insert "\n")
           (setq details-start (point))
           (unless (string-empty-p lemma)
             (insert "    " (propertize "Lemma: " 'face 'shadow)
                     (propertize lemma 'face 'samskritam-analysis-lemma-face)
                     "\n"))
           (unless (string-empty-p tag)
             (insert "    " (propertize "Grammar: " 'face 'shadow)
                     (propertize tag 'face 'samskritam-analysis-tag-face)
                     "\n"))
           (when sources
             (insert "    " (propertize "Sources: " 'face 'shadow)
                     (string-join sources "; ") "\n"))
           (setq details-end (point)
                 overlay (make-overlay details-start details-end))
           (overlay-put overlay 'samskritam-analysis-detail t)
           (button-put button 'samskritam-details-overlay overlay)
           (add-text-properties
            block-start details-end
            (list 'samskritam-token token
                  'samskritam-details-overlay overlay))
           (insert "\n")))
        (goto-char (point-min))
        (forward-button 1 nil nil)))))

(defun samskritam--analysis-in-progress-p ()
  "Return non-nil when a grammar request is active in the current buffer."
  (or samskritam--analysis-request-id
      (buffer-live-p samskritam--analysis-request-buffer)))

(defun samskritam--kill-request-buffer (buffer)
  "Silently stop and kill URL request BUFFER, following redirects."
  (let (visited)
    (while (and (buffer-live-p buffer)
                (not (memq buffer visited)))
      (push buffer visited)
      (let ((next (with-current-buffer buffer
                    (and (boundp 'url-redirect-buffer)
                         url-redirect-buffer)))
            (proc (get-buffer-process buffer)))
        (when proc
          (set-process-query-on-exit-flag proc nil)
          (delete-process proc))
        (let ((kill-buffer-query-functions nil))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))
        (setq buffer next)))))

(defun samskritam--analysis-response-body ()
  "Parse the JSON body in the current URL response buffer."
  (goto-char (point-min))
  (if (and (boundp 'url-http-end-of-headers)
           url-http-end-of-headers)
      (goto-char url-http-end-of-headers)
    (unless (re-search-forward "\r?\n\r?\n" nil t)
      (error "DharmaMitra returned a malformed HTTP response")))
  (if (and (fboundp 'json-parse-buffer)
           (or (not (fboundp 'json-available-p))
               (json-available-p)))
      (json-parse-buffer :object-type 'alist
                         :array-type 'list
                         :null-object nil
                         :false-object nil)
    (let ((json-object-type 'alist)
          (json-array-type 'list)
          (json-null nil)
          (json-false nil))
      (json-read-from-string
       (decode-coding-string
        (buffer-substring-no-properties (point) (point-max))
        'utf-8)))))

(defun samskritam--analysis-response-callback
    (status result-buffer cache-key script &optional request-id)
  "Handle DharmaMitra response STATUS for RESULT-BUFFER and CACHE-KEY.
SCRIPT determines the output script used for forms and lemmas.
REQUEST-ID identifies the originating request across HTTP redirects."
  (let ((response-buffer (current-buffer))
        (http-status
         (and (boundp 'url-http-response-status)
              url-http-response-status)))
    (unwind-protect
        (when (buffer-live-p result-buffer)
          (with-current-buffer result-buffer
            (when (if request-id
                      (eq samskritam--analysis-request-id request-id)
                    (eq samskritam--analysis-request-buffer response-buffer))
              (when (timerp samskritam--analysis-timeout-timer)
                (cancel-timer samskritam--analysis-timeout-timer))
              (setq samskritam--analysis-timeout-timer nil
                    samskritam--analysis-request-buffer nil
                    samskritam--analysis-request-id nil)
              (let ((request-error (plist-get status :error)))
                (cond
                 (request-error
                  (samskritam--render-analysis-error
                   result-buffer
                   (format "DharmaMitra request failed: %s" request-error)))
                 ((and http-status (>= http-status 400))
                  (samskritam--render-analysis-error
                   result-buffer
                   (format "DharmaMitra returned HTTP %d" http-status)))
                 (t
                  (condition-case err
                      (let* ((response
                              (with-current-buffer response-buffer
                                (samskritam--analysis-response-body)))
                             (data
                              (samskritam--normalize-dharmamitra-response
                               response script)))
                        (puthash cache-key data samskritam--analysis-cache)
                        (samskritam--render-analysis result-buffer data)
                        (message "DharmaMitra grammar analysis complete"))
                    (error
                     (samskritam--render-analysis-error
                      result-buffer
                      (format "Could not read DharmaMitra response: %s"
                              (error-message-string err)))))))))))
      (samskritam--kill-request-buffer response-buffer))))

(defun samskritam--analysis-timeout (result-buffer request-id)
  "Stop the timed-out request REQUEST-ID and update RESULT-BUFFER."
  (when (buffer-live-p result-buffer)
    (with-current-buffer result-buffer
      (when (eq samskritam--analysis-request-id request-id)
        (samskritam--stop-analysis-request)
        (samskritam--render-analysis-error
         result-buffer
         (format "DharmaMitra analysis timed out after %d seconds"
                 samskritam-dharmamitra-timeout))))))

(defun samskritam--start-analysis-request (buffer text cache-key)
  "Start asynchronous analysis of TEXT, displaying it in BUFFER."
  (let* ((script (if (samskritam--devanagari-p text)
                     'devanagari
                   'iast))
         (request-text (if (eq script 'devanagari)
                           (samskritam--devanagari-to-iast text)
                         text))
         (request-id (cons nil nil))
         (url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/json; charset=utf-8")
            ("Accept" . "application/json")))
         (url-request-data
          (encode-coding-string
           (json-encode
            `(("texts" . [,request-text])
              ("mode" . "unsandhied-lemma-morphosyntax")
              ("human_readable_tags" . t)
              ("grammar_type" . ,samskritam-dharmamitra-grammar-style)))
           'utf-8))
         request-buffer)
    ;; Record request identity before `url-retrieve' so synchronous callbacks
    ;; and HTTP redirects are both recognized.
    (with-current-buffer buffer
      (setq samskritam--analysis-request-id request-id
            samskritam--analysis-request-buffer nil))
    (condition-case err
        (setq request-buffer
              (url-retrieve samskritam-dharmamitra-endpoint
                            #'samskritam--analysis-response-callback
                            (list buffer cache-key script request-id)
                            t t))
      (error
       (with-current-buffer buffer
         (when (eq samskritam--analysis-request-id request-id)
           (setq samskritam--analysis-request-id nil)))
       (samskritam--render-analysis-error
        buffer
        (format "Could not start the DharmaMitra request: %s"
                (error-message-string err)))
       (user-error "Could not start the DharmaMitra request: %s"
                   (error-message-string err))))
    (unless (bufferp request-buffer)
      (with-current-buffer buffer
        (when (eq samskritam--analysis-request-id request-id)
          (setq samskritam--analysis-request-id nil)))
      (samskritam--render-analysis-error
       buffer "Could not start the DharmaMitra request")
      (user-error "Could not start the DharmaMitra request"))
    (with-current-buffer buffer
      (when (eq samskritam--analysis-request-id request-id)
        (setq samskritam--analysis-request-buffer request-buffer
              samskritam--analysis-timeout-timer
              (run-at-time samskritam-dharmamitra-timeout nil
                           #'samskritam--analysis-timeout
                           buffer request-id))))))

(defun samskritam--stop-analysis-request ()
  "Release the current analysis buffer's pending request and timer."
  (let ((request-buffer samskritam--analysis-request-buffer)
        (timer samskritam--analysis-timeout-timer))
    ;; Detach first so a late callback cannot render a canceled request.
    (setq samskritam--analysis-request-id nil
          samskritam--analysis-request-buffer nil
          samskritam--analysis-timeout-timer nil)
    (when (timerp timer)
      (cancel-timer timer))
    (samskritam--kill-request-buffer request-buffer)))

(defun samskritam-cancel-analysis ()
  "Cancel the in-progress DharmaMitra request in this analysis buffer."
  (interactive)
  (unless (samskritam--analysis-in-progress-p)
    (user-error "No grammar request is in progress"))
  (samskritam--stop-analysis-request)
  (samskritam--render-analysis-error (current-buffer)
                                     "DharmaMitra analysis canceled"))

(defun samskritam-analysis-refresh ()
  "Request a fresh analysis of the current source text."
  (interactive)
  (unless (derived-mode-p 'samskritam-analysis-mode)
    (user-error "Not in a Samskritam analysis buffer"))
  (unless (and (stringp samskritam-analysis-source-text)
               (not (string-empty-p samskritam-analysis-source-text)))
    (user-error "No source text to analyze"))
  (when (and samskritam-dharmamitra-max-characters
             (> (length samskritam-analysis-source-text)
                samskritam-dharmamitra-max-characters))
    (user-error "Analysis text exceeds the %d character limit"
                samskritam-dharmamitra-max-characters))
  (samskritam--confirm-dharmamitra-request)
  (samskritam--stop-analysis-request)
  (setq samskritam--analysis-cache-key
        (samskritam--analysis-cache-key samskritam-analysis-source-text))
  (remhash samskritam--analysis-cache-key samskritam--analysis-cache)
  (samskritam--render-analysis-loading (current-buffer)
                                       samskritam-analysis-source-text)
  (samskritam--start-analysis-request
   (current-buffer)
   samskritam-analysis-source-text
   samskritam--analysis-cache-key))

(transient-define-prefix samskritam-analysis-transient ()
  "Transient for navigating and using a grammar analysis."
  [:description
   (lambda ()
     (let ((token (ignore-errors (samskritam--analysis-current-token))))
       (format "Samskritam Grammar%s"
               (if token
                   (format " — %s" (plist-get token :form))
                 ""))))]
  [["Navigate"
    ("n" "Next token" samskritam-analysis-next-token :transient t)
    ("p" "Previous token" samskritam-analysis-previous-token :transient t)
    ("RET" "Toggle details" samskritam-analysis-toggle-details :transient t)]
   ["Current token"
    ("d" "Look up lemma" samskritam-analysis-lookup-lemma)
    ("D" "Choose dictionary" samskritam-analysis-choose-dictionary)
    ("t" "Translate token" samskritam-analysis-translate-token)
    ("c" "Copy lemma" samskritam-analysis-copy-lemma :transient t)
    ("o" "Open source" samskritam-analysis-open-source)]
   ["Passage and request"
    ("T" "Translate passage" samskritam-analysis-translate-passage)
    ("g" "Analyze again" samskritam-analysis-refresh)
    ("x" "Cancel request" samskritam-cancel-analysis
     :inapt-if-not samskritam--analysis-in-progress-p)
    ("b" "Back to source" samskritam-analysis-back-to-source)
    ("q" "Quit analysis" samskritam-analysis-quit)]])

(define-derived-mode samskritam-analysis-mode special-mode
  "Samskritam-Analysis"
  "Major mode for navigating Samskritam grammar analysis."
  :group 'samskritam
  (add-to-invisibility-spec 'samskritam-analysis-detail)
  (add-hook 'kill-buffer-hook #'samskritam--stop-analysis-request nil t)
  (setq-local header-line-format
              " DharmaMitra API | [n/p] token  [RET] details  [d/D] dictionary  [t] translate  [s/?] actions  [b] source  [q] quit"))

(define-key samskritam-analysis-mode-map (kbd "n")
            #'samskritam-analysis-next-token)
(define-key samskritam-analysis-mode-map (kbd "p")
            #'samskritam-analysis-previous-token)
(define-key samskritam-analysis-mode-map (kbd "RET")
            #'samskritam-analysis-toggle-details)
(define-key samskritam-analysis-mode-map (kbd "d")
            #'samskritam-analysis-lookup-lemma)
(define-key samskritam-analysis-mode-map (kbd "D")
            #'samskritam-analysis-choose-dictionary)
(define-key samskritam-analysis-mode-map (kbd "t")
            #'samskritam-analysis-translate-token)
(define-key samskritam-analysis-mode-map (kbd "T")
            #'samskritam-analysis-translate-passage)
(define-key samskritam-analysis-mode-map (kbd "c")
            #'samskritam-analysis-copy-lemma)
(define-key samskritam-analysis-mode-map (kbd "o")
            #'samskritam-analysis-open-source)
(define-key samskritam-analysis-mode-map (kbd "g")
            #'samskritam-analysis-refresh)
(define-key samskritam-analysis-mode-map (kbd "x")
            #'samskritam-cancel-analysis)
(define-key samskritam-analysis-mode-map (kbd "b")
            #'samskritam-analysis-back-to-source)
(define-key samskritam-analysis-mode-map (kbd "q")
            #'samskritam-analysis-quit)
(define-key samskritam-analysis-mode-map (kbd "s")
            #'samskritam-analysis-transient)
(define-key samskritam-analysis-mode-map (kbd "?")
            #'samskritam-analysis-transient)

;;;###autoload
(defun samskritam-analyze-text (&optional text)
  "Analyze Sanskrit TEXT with DharmaMitra in a navigable buffer.
Interactively, analyze the active region or sentence around point.  When
neither is available, prompt for text.  Requests are asynchronous."
  (interactive)
  (let* ((source-buffer (current-buffer))
         (source-position (point))
         (text (string-trim
                (or text
                    (samskritam--analysis-text-at-point)
                    (read-string "Sanskrit text to analyze: "))))
         (cache-key (samskritam--analysis-cache-key text))
         (cached (gethash cache-key samskritam--analysis-cache)))
    (when (string-empty-p text)
      (user-error "No Sanskrit text to analyze"))
    (when (and samskritam-dharmamitra-max-characters
               (> (length text) samskritam-dharmamitra-max-characters))
      (user-error "Analysis text exceeds the %d character limit"
                  samskritam-dharmamitra-max-characters))
    (unless cached
      (samskritam--confirm-dharmamitra-request))
    (let ((buffer (get-buffer-create "*Samskritam Grammar*"))
          (source-marker (with-current-buffer source-buffer
                           (copy-marker source-position))))
      (with-current-buffer buffer
        (unless (derived-mode-p 'samskritam-analysis-mode)
          (samskritam-analysis-mode))
        (samskritam--stop-analysis-request)
        (when (markerp samskritam-analysis-source-marker)
          (set-marker samskritam-analysis-source-marker nil))
        (setq samskritam-analysis-source-text text
              samskritam-analysis-source-marker source-marker
              samskritam--analysis-cache-key cache-key))
      (if cached
          (samskritam--render-analysis buffer cached)
        (samskritam--render-analysis-loading buffer text)
        (samskritam--start-analysis-request buffer text cache-key))
      (pop-to-buffer buffer))))

(defun samskritam--set-default-dictionary-action ()
  "Prompt for and set the default dictionary."
  (interactive)
  (let ((new-dict (completing-read
                   "Default Dictionary: "
                   (mapcar #'car samskritam-ambuda-dict-choices)
                   nil t nil nil samskritam-default-dictionary)))
    (unless (string-empty-p new-dict)
      (customize-set-variable 'samskritam-default-dictionary new-dict)
      (message "Default dictionary set to: %s" new-dict))))

(defun samskritam--set-keymap-prefix-action ()
  "Prompt for and set the Samskritam keymap prefix."
  (interactive)
  (let ((new-prefix
         (read-string "Keymap Prefix: " samskritam-keymap-prefix)))
    (unless (string-empty-p new-prefix)
      (customize-set-variable 'samskritam-keymap-prefix new-prefix)
      (message "Keymap prefix set to: %s" new-prefix))))

(defun samskritam--set-translation-language-action ()
  "Prompt for and set the non-Sanskrit translation language code."
  (interactive)
  (let ((new-language
         (read-string "Translation language code: "
                      samskritam-translation-language)))
    (setq new-language (string-trim new-language))
    (unless (string-empty-p new-language)
      (customize-set-variable
       'samskritam-translation-language new-language)
      (message "Translation language set to: %s"
               samskritam-translation-language))))

(defun samskritam--set-grammar-style-action ()
  "Prompt for the DharmaMitra grammar terminology style."
  (interactive)
  (let ((style
         (completing-read "Grammar terminology: "
                          '("western" "indic") nil t nil nil
                          samskritam-dharmamitra-grammar-style)))
    (customize-set-variable 'samskritam-dharmamitra-grammar-style style)
    (message "Grammar terminology set to: %s" style)))

(defun samskritam--save-settings ()
  "Persist the settings exposed by `samskritam-settings-transient'."
  (interactive)
  (customize-save-variable
   'samskritam-default-dictionary samskritam-default-dictionary)
  (customize-save-variable
   'samskritam-keymap-prefix samskritam-keymap-prefix)
  (customize-save-variable
   'samskritam-translation-language samskritam-translation-language)
  (customize-save-variable
   'samskritam-dharmamitra-grammar-style
   samskritam-dharmamitra-grammar-style)
  (message "Settings saved."))

(transient-define-prefix samskritam-settings-transient ()
  "Samskritam Settings."
  ["Preferences"
   ("d" "Default Dictionary" samskritam--set-default-dictionary-action
    :transient t)
   ("k" "Keymap Prefix" samskritam--set-keymap-prefix-action :transient t)
   ("l" "Translation Language" samskritam--set-translation-language-action
    :transient t)
   ("g" "Grammar Terminology" samskritam--set-grammar-style-action
    :transient t)]
  ["Persistence"
   ("s" "Save Settings" samskritam--save-settings :transient t)
   ("q" "Quit" transient-quit-one)])

(transient-define-prefix samskritam--transient-display ()
  "Display the Samskritam transient."
  [:description (lambda () (format "Samskritam - Word: %s | Buffer: %s"
                                   (or samskritam--current-word "none")
                                   (buffer-name)))]
  [
   ["Actions"
    ("W" "Enter Word" samskritam--enter-word-action)
    ("d" "Define at Point" samskritam-define-word-at-point-choice
     :if-mode '(text-mode org-mode))
    ("t" "Sanskrit -> translation language"
     samskritam--translate-current-from-sanskrit
     :description (lambda ()
                    (format "Sanskrit -> %s"
                            samskritam-translation-language))
     :inapt-if-not (lambda () samskritam--current-word))
    ("T" "Translation language -> Sanskrit"
     samskritam--translate-current-to-sanskrit
     :description (lambda ()
                    (format "%s -> Sanskrit"
                            samskritam-translation-language))
     :inapt-if-not (lambda () samskritam--current-word))]
   ["Dictionaries"
    ("a" "Apte"       (lambda () (interactive)
                     (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "Apte")))
                       (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("k" "Apte-Kosh"  (lambda () (interactive)
                     (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "Apte-Kosh")))
                       (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("m" "MW" (lambda () (interactive)
             (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "MW")))
               (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("s" "Shabdasagara" (lambda () (interactive)
                       (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "Shabdasagara")))
                         (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("v" "Vacaspatyam" (lambda () (interactive)
                      (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "Vacaspatyam")))
                        (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("h" "Shabdarthakausubha" (lambda () (interactive)
                             (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "Shabdarthakausubha")))
                               (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("o" "Amarakosha" (lambda () (interactive)
                     (let ((dict-buffer (samskritam--fetch-definition samskritam--current-word "Amarakosha")))
                       (samskritam--display-dictionary-buffer dict-buffer)))
     :inapt-if-not (lambda () samskritam--current-word))
    ("*" "All" samskritam--lookup-all-dictionaries
     :inapt-if-not (lambda () samskritam--current-word))]
   ]
  [
   ["Show Buffers"
    ("A" "Show Apte" (lambda () (interactive) (samskritam--show-dictionary-buffer "Apte")))
    ("K" "Show Apte-Kosh" (lambda () (interactive) (samskritam--show-dictionary-buffer "Apte-Kosh")))
    ("M" "Show MW" (lambda () (interactive) (samskritam--show-dictionary-buffer "MW")))
    ("S" "Show Shabdasagara" (lambda () (interactive) (samskritam--show-dictionary-buffer "Shabdasagara")))
    ("V" "Show Vacaspatyam" (lambda () (interactive) (samskritam--show-dictionary-buffer "Vacaspatyam")))
    ("H" "Show Shabdarthakausubha" (lambda () (interactive) (samskritam--show-dictionary-buffer "Shabdarthakausubha")))
    ("O" "Show Amarakosha" (lambda () (interactive) (samskritam--show-dictionary-buffer "Amarakosha")))]
   ]
  [
   ["Analysis"
    ("g" "Grammar with DharmaMitra" samskritam-analyze-text)]
   ["Settings"
    ("i" "Toggle IME" samskritam--toggle-input-method :transient t)
    ("c" "Settings" samskritam-settings-transient)]
   [""
    ("q" "Quit" transient-quit-one)]
   ]
  )

;; User-facing wrapper function
;;;###autoload
(defun samskritam-transient (&optional word)
  "Display the Samskritam transient for optional WORD."
  (setq samskritam--current-word word)
  (samskritam--transient-display))


;; Main command called by user
;;;###autoload
(defun samskritam ()
  "Open the Samskritam transient.
Capture the word at point for context."
  (interactive)
  (samskritam--capture-original-context)
  (samskritam-transient (samskritam--get-word-at-point)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;; Devanagari Script ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Input method and key binding configuration.
(defvar samskritam-alternative-input-methods
  '(("devanagari-inscript" . [?\C-\\])))

(defvar samskritam-default-input-method
  (caar samskritam-alternative-input-methods))


;;;###autoload
(defun samskritam-toggle-alternative-input-method (method &optional arg interactive)
  "METHOD to toggle input method.  Takes in INTERACTIVE ARG."
  (if arg
      (toggle-input-method arg interactive)
    (let ((previous-input-method current-input-method))
      (when current-input-method
        (deactivate-input-method))
      (unless (and previous-input-method
                   (string= previous-input-method method))
        (activate-input-method method)))))

(defun samskritam-reload-alternative-input-methods ()
  "Load alternative input method."
  (dolist (config samskritam-alternative-input-methods)
    (let ((method (car config)))
      (define-key samskritam-mode-map (cdr config)
                  (lambda (&optional arg interactive)
                    (interactive "P\np")
                    (samskritam-toggle-alternative-input-method
                     method arg interactive))))))

(defun samskritam--display-dictionary-buffer (buffer)
  "Display BUFFER in a dedicated, reusable dictionary window."
  (when buffer
    (if (and samskritam-dictionary-window
             (window-live-p samskritam-dictionary-window)
             (not (one-window-p)))
        (set-window-buffer samskritam-dictionary-window buffer)
      (let ((new-window (split-window-below)))
        (set-window-buffer new-window buffer)
        (setq samskritam-dictionary-window new-window)))
    (with-current-buffer buffer
      (unless (eq major-mode 'samskritam-dictionary-mode)
        (samskritam-dictionary-mode))
      (samskritam--standardize-delimiters))
    (select-window samskritam-dictionary-window)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defvar samskritam-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c d") 'samskritam-define-word-at-point)
    (define-key map (kbd "C-c D") 'samskritam--enter-word-action)
    (define-key map (kbd samskritam-keymap-prefix) 'samskritam)
    (setq samskritam--bound-keymap-prefix samskritam-keymap-prefix)
    map)
  "Keymap for `samskritam-mode'.")

;;;###autoload
(define-minor-mode samskritam-mode
  "Toggle Samskritam mode."
  :global t
  :version "0.4.0"
  :lighter samskritam-mode-line
  :group 'samskritam
  :keymap samskritam-mode-map

  (if samskritam-mode
      (progn
	(samskritam-reload-alternative-input-methods)
	(message "Samskritam mode activated"))
    (message "Samskritam mode deactivated")))

;;;; राम
(provide 'samskritam)

;;; samskritam.el ends here
