;;; samskritam-test.el --- Tests for samskritam.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(load-file (expand-file-name "../samskritam.el" (file-name-directory load-file-name)))

(ert-deftest samskritam-ambuda-response-text-extracts-dictionary-items ()
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\n\n"
            "<html><body>"
            "<div id=\"dict--response\">"
            "<ul>"
            "<li class=\"dict-entry mw-entry\"><span lang=\"sa\">राम</span> m. Rama</li>"
            "<li class=\"dict-entry mw-entry\">pleasing, charming</li>"
            "</ul>"
            "</div>"
            "</body></html>")
    (should (equal (samskritam--ambuda-response-text)
                   "• राम m. Rama\n• pleasing, charming"))))

(ert-deftest samskritam-ambuda-response-text-returns-empty-string-with-no-items ()
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\n\n"
            "<html><body><div id=\"dict--response\"></div></body></html>")
    (should (equal (samskritam--ambuda-response-text) ""))))

(ert-deftest samskritam-ambuda-response-text-returns-nil-without-response ()
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\n\n<html><body></body></html>")
    (should-not (samskritam--ambuda-response-text))))

(ert-deftest samskritam-ambuda-response-text-handles-crlf-headers ()
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\nContent-Type: text/html\r\n\r\n"
            "<html><body><div id=\"dict--response\">"
            "<ul><li>राम m. Rama</li></ul></div></body></html>")
    (should (equal (samskritam--ambuda-response-text)
                   "• राम m. Rama"))))

(ert-deftest samskritam-mode-preserves-global-bindings ()
  (let* ((prefix (kbd samskritam-keymap-prefix))
         (input-key (kbd "C-\\"))
         (old-prefix-binding (lookup-key global-map prefix))
         (old-input-binding (lookup-key global-map input-key)))
    (unwind-protect
        (progn
          (define-key global-map prefix #'ignore)
          (define-key global-map input-key #'ignore)
          (samskritam-mode 1)
          (should (eq (key-binding prefix) #'samskritam))
          (should-not (eq (key-binding input-key) #'ignore))
          (samskritam-mode -1)
          (should (eq (key-binding prefix) #'ignore))
          (should (eq (key-binding input-key) #'ignore)))
      (samskritam-mode -1)
      (define-key global-map prefix
                  (unless (integerp old-prefix-binding) old-prefix-binding))
      (define-key global-map input-key
                  (unless (integerp old-input-binding) old-input-binding)))))

(ert-deftest samskritam-keymap-prefix-setter-refreshes-mode-map ()
  (let ((original samskritam-keymap-prefix)
        (new-prefix "C-c z"))
    (unwind-protect
        (progn
          (customize-set-variable 'samskritam-keymap-prefix new-prefix)
          (should (eq (lookup-key samskritam-mode-map (kbd new-prefix))
                      #'samskritam))
          (should-not (lookup-key samskritam-mode-map (kbd original))))
      (customize-set-variable 'samskritam-keymap-prefix original))))

(ert-deftest samskritam-main-transient-uses-unique-settings-key ()
  (let ((samskritam--current-word "rama"))
    (unwind-protect
        (progn
          (transient-setup 'samskritam--transient-display)
          (let ((show-command
                 (lookup-key transient--transient-map (kbd "S")))
                (settings-command
                 (lookup-key transient--transient-map (kbd "c"))))
            (should (commandp show-command))
            (should (eq settings-command #'samskritam-settings-transient))
            (should-not (eq show-command settings-command))))
      (transient--emergency-exit))))

(ert-deftest samskritam-main-transient-exposes-directional-translations ()
  (let ((samskritam--current-word "rama"))
    (unwind-protect
        (progn
          (transient-setup 'samskritam--transient-display)
          (should (eq (lookup-key transient--transient-map (kbd "t"))
                      #'samskritam--translate-current-from-sanskrit))
          (should (eq (lookup-key transient--transient-map (kbd "T"))
                      #'samskritam--translate-current-to-sanskrit)))
      (transient--emergency-exit))))

(ert-deftest samskritam-main-transient-exposes-grammar-analysis ()
  (let ((samskritam--current-word "rama"))
    (unwind-protect
        (progn
          (transient-setup 'samskritam--transient-display)
          (should (eq (lookup-key transient--transient-map (kbd "g"))
                      #'samskritam-analyze-text)))
      (transient--emergency-exit))))

(ert-deftest samskritam-translation-uses-explicit-directions ()
  (let ((samskritam-translation-language "en")
        calls)
    (cl-letf (((symbol-function 'samskritam--ensure-google-translate)
               #'ignore)
              ((symbol-function 'google-translate-translate)
               (lambda (source target text &optional destination)
                 (push (list source target text destination) calls))))
      (samskritam-translate-from-sanskrit "  राम  ")
      (samskritam-translate-to-sanskrit "  Rama  "))
    (should (equal (nreverse calls)
                   '(("sa" "en" "राम" nil)
                     ("en" "sa" "Rama" nil))))))

(ert-deftest samskritam-translation-rejects-empty-text ()
  (should-error (samskritam-translate-from-sanskrit "   ")
                :type 'user-error))

(ert-deftest samskritam-translation-explains-missing-optional-package ()
  (cl-letf (((symbol-function 'require)
             (lambda (feature &optional _filename _noerror)
               (unless (eq feature 'google-translate)
                 (error "Unexpected feature: %S" feature)))))
    (should-error (samskritam--ensure-google-translate)
                  :type 'user-error)))

(ert-deftest samskritam-translation-registers-sanskrit-display-name ()
  (let* ((variable 'google-translate-supported-languages-alist)
         (was-bound (boundp variable))
         (old-value (and was-bound (symbol-value variable))))
    (unwind-protect
        (progn
          (set variable nil)
          (cl-letf (((symbol-function 'require)
                     (lambda (feature &optional _filename _noerror)
                       (eq feature 'google-translate)))
                    ((symbol-function 'google-translate-translate)
                     #'ignore))
            (samskritam--ensure-google-translate))
          (should (equal (assoc "Sanskrit" (symbol-value variable))
                         '("Sanskrit" . "sa"))))
      (if was-bound
          (set variable old-value)
        (makunbound variable)))))

(ert-deftest samskritam-enter-word-captures-current-context ()
  (let ((source-a (generate-new-buffer " source-a"))
        (source-b (generate-new-buffer " source-b"))
        samskritam-original-buffer
        captured-word)
    (unwind-protect
        (progn
          (with-current-buffer source-a
            (samskritam--capture-original-context))
          (with-current-buffer source-b
            (cl-letf (((symbol-function 'samskritam--get-word-from-user)
                       (lambda () "rama"))
                      ((symbol-function 'samskritam-transient)
                       (lambda (word) (setq captured-word word))))
              (samskritam--enter-word-action)))
          (should (eq samskritam-original-buffer source-b))
          (should (equal captured-word "rama")))
      (kill-buffer source-a)
      (kill-buffer source-b))))

(ert-deftest samskritam-folding-preserves-unrelated-overlays ()
  (with-temp-buffer
    (insert "## rama\nmeaning\n")
    (samskritam-dictionary-mode)
    (let ((external (make-overlay 10 13)))
      (overlay-put external 'external t)
      (goto-char 11)
      (samskritam-toggle-definition-folding)
      (should (overlay-buffer external))
      (should (= (seq-count
                  (lambda (overlay)
                    (overlay-get overlay 'samskritam-fold))
                  (overlays-in (point-min) (point-max)))
                 1))
      (samskritam-unfold-all-definitions)
      (should (overlay-buffer external))
      (should-not (seq-find
                   (lambda (overlay)
                     (overlay-get overlay 'samskritam-fold))
                   (overlays-in (point-min) (point-max)))))))

(ert-deftest samskritam-standardizes-legacy-delimiters ()
  (with-temp-buffer
    (insert ";;;;;;;;;;;;\n;;; rama\n;;;;;;;;;;;;\nmeaning\n"
            ";;;;;;;;;;;;;;; sita ;;;;;;;;;;;;;;;\nmeaning\n")
    (samskritam--standardize-delimiters)
    (should (equal (samskritam--extract-words-from-buffer)
                   '("rama" "sita")))
    (should-not (string-match-p ";;;;;;;;;;;;;;;" (buffer-string)))))

(ert-deftest samskritam-sentence-at-point-recognizes-danda ()
  (with-temp-buffer
    (insert "रामो वनं गच्छति। सीता फलम् खादति॥")
    (goto-char (point-min))
    (search-forward "सीता")
    (should (equal (samskritam--sentence-at-point)
                   "सीता फलम् खादति॥"))
    (goto-char (point-max))
    (should (equal (samskritam--sentence-at-point)
                   "सीता फलम् खादति॥")))
  (with-temp-buffer
    (insert "रामो वनं गच्छति।।")
    (goto-char (point-max))
    (should (equal (samskritam--sentence-at-point)
                   "रामो वनं गच्छति।।")))
  (with-temp-buffer
    (insert "रामो वनं गच्छति।। सीता फलम् खादति।।")
    (goto-char (point-min))
    (search-forward "वनं")
    (should (equal (samskritam--sentence-at-point)
                   "रामो वनं गच्छति।।"))
    (goto-char (point-min))
    (search-forward "गच्छति।")
    (should (equal (samskritam--sentence-at-point)
                   "रामो वनं गच्छति।।"))
    (goto-char (point-max))
    (should (equal (samskritam--sentence-at-point)
                   "सीता फलम् खादति।।")))
  (with-temp-buffer
    (insert "rāmo vanaṃ gacchati..")
    (goto-char (point-max))
    (should (equal (samskritam--sentence-at-point)
                   "rāmo vanaṃ gacchati..")))
  (with-temp-buffer
    (insert "।।")
    (goto-char (point-max))
    (should-not (samskritam--sentence-at-point)))
  (with-temp-buffer
    (insert "रामः।   \n   सीता।")
    (goto-char (point-min))
    (search-forward "रामः। ")
    (should-not (samskritam--sentence-at-point))))

(ert-deftest samskritam-transliterates-devanagari-to-iast ()
  (should (equal (samskritam--devanagari-to-iast
                  "रामो वनं गच्छति।")
                 "rāmo vanaṃ gacchati."))
  (should (equal (samskritam--devanagari-to-iast
                  "संस्कृतम् कृष्णः ज्ञानम् श्रीः")
                 "saṃskṛtam kṛṣṇaḥ jñānam śrīḥ"))
  (should (equal (samskritam--devanagari-to-iast
                  "अग्निमीळे पुरोहितं")
                 "agnimīḻe purohitaṃ")))

(ert-deftest samskritam-transliterates-iast-to-devanagari ()
  (should (equal (samskritam--iast-to-devanagari "am̐") "अँ"))
  (should (equal (samskritam--iast-to-devanagari
                  "rāmaḥ vanam gacchati")
                 "रामः वनम् गच्छति"))
  (should (equal (samskritam--iast-to-devanagari
                  "saṃskṛtam kṛṣṇa jñāna śrī")
                 "संस्कृतम् कृष्ण ज्ञान श्री"))
  (should (equal (samskritam--iast-to-devanagari
                  "Rāmaḥ Śrīḥ agnimīḻe")
                 "रामः श्रीः अग्निमीळे")))

(ert-deftest samskritam-normalizes-dharmamitra-response ()
  (let* ((response
          '(((sentence . "rāmo vanaṃ gacchati")
             (grammatical_analysis
              . (((lemma . "rāma")
                  (unsandhied . "rāmaḥ")
                  (tag . "Case=Nominative, Number=Singular")
                  (meanings
                   . (((meaning . "A deliberately discarded definition")
                       (source . "Monier-Williams")
                       (page_link . "https://example.test/mw")))))
                 ((lemma . "gam")
                  (unsandhied . "gacchati")
                  (tag . "Person=Third")
                  (meanings . nil))))
             (notice . nil))))
         (data (samskritam--normalize-dharmamitra-response response))
         (tokens (plist-get data :tokens)))
    (should (equal (plist-get data :sentences)
                   '("rāmo vanaṃ gacchati")))
    (should (= (length tokens) 2))
    (should (equal (plist-get (car tokens) :form) "rāmaḥ"))
    (should (equal (plist-get (car tokens) :lemma) "rāma"))
    (should (equal (plist-get (car tokens) :api-lemma) "rāma"))
    (should (equal (plist-get (car (plist-get (car tokens) :sources))
                              :url)
                   "https://example.test/mw"))
    (should-not (string-match-p
                 "discarded definition"
                 (prin1-to-string data)))))

(ert-deftest samskritam-normalizes-dharmamitra-response-in-source-script ()
  (let* ((response
          '(((sentence . "rāmo vanaṃ gacchati")
             (grammatical_analysis
              . (((lemma . "rāma") (unsandhied . "rāmaḥ")
                  (tag . "Case=Nominative") (meanings . nil))
                 ((lemma . "vana") (unsandhied . "vanam")
                  (tag . "Case=Accusative") (meanings . nil))
                 ((lemma . "gam") (unsandhied . "gacchati")
                  (tag . "Person=Third") (meanings . nil))))
             (notice . nil))))
         (data (samskritam--normalize-dharmamitra-response
                response 'devanagari))
         (tokens (plist-get data :tokens)))
    (should (equal (mapcar (lambda (token) (plist-get token :form)) tokens)
                   '("रामः" "वनम्" "गच्छति")))
    (should (equal (mapcar (lambda (token) (plist-get token :lemma)) tokens)
                   '("राम" "वन" "गम्")))
    (should (equal (plist-get (car tokens) :api-form) "rāmaḥ"))))

(ert-deftest samskritam-analysis-buffer-navigates-normalized-tokens ()
  (let ((buffer (generate-new-buffer " *samskritam-analysis-test*"))
        (data '(:tokens
                ((:form "rāmaḥ" :lemma "rāma"
                  :tag "Case=Nominative" :sources nil)
                 (:form "gacchati" :lemma "gam"
                  :tag "Person=Third" :sources nil))
                :notices nil)))
    (unwind-protect
        (with-current-buffer buffer
          (samskritam-analysis-mode)
          (setq samskritam-analysis-source-text "rāmo gacchati")
          (samskritam--render-analysis buffer data)
          (should (string-match-p "Analysis generated by the DharmaMitra API[.]"
                                  (buffer-string)))
          (should (string-match-p "DharmaMitra API" header-line-format))
          (should (equal (plist-get (samskritam--analysis-current-token)
                                    :lemma)
                         "rāma"))
          (samskritam-analysis-next-token)
          (should (equal (plist-get (samskritam--analysis-current-token)
                                    :lemma)
                         "gam"))
          (let ((overlay (samskritam--analysis-details-overlay)))
            (should-not (overlay-get overlay 'invisible))
            (samskritam-analysis-toggle-details)
            (should (eq (overlay-get overlay 'invisible)
                        'samskritam-analysis-detail))))
      (kill-buffer buffer))))

(ert-deftest samskritam-analysis-transient-exposes-workspace-actions ()
  (let ((buffer (generate-new-buffer " *samskritam-transient-test*"))
        (data '(:tokens
                ((:form "rāmaḥ" :lemma "rāma"
                  :tag "Case=Nominative" :sources nil))
                :notices nil)))
    (unwind-protect
        (with-current-buffer buffer
          (samskritam-analysis-mode)
          (setq samskritam-analysis-source-text "rāmaḥ")
          (samskritam--render-analysis buffer data)
          (transient-setup 'samskritam-analysis-transient)
          (should (eq (lookup-key transient--transient-map (kbd "RET"))
                      #'samskritam-analysis-toggle-details))
          (should (eq (lookup-key transient--transient-map (kbd "d"))
                      #'samskritam-analysis-lookup-lemma))
          (should (eq (lookup-key transient--transient-map (kbd "t"))
                      #'samskritam-analysis-translate-token))
          (should (eq (lookup-key transient--transient-map (kbd "q"))
                      #'samskritam-analysis-quit)))
      (when transient-current-command
        (transient--emergency-exit))
      (kill-buffer buffer))))

(ert-deftest samskritam-analysis-reuses-session-cache ()
  (let* ((samskritam-dharmamitra-confirm-before-send t)
         (text "rāmaḥ")
         (cache-key (samskritam--analysis-cache-key text))
         (data '(:tokens
                 ((:form "rāmaḥ" :lemma "rāma"
                   :tag "Case=Nominative" :sources nil))
                 :notices nil)))
    (unwind-protect
        (progn
          (puthash cache-key data samskritam--analysis-cache)
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (&rest _)
                       (ert-fail "Cached analysis should not prompt")))
                    ((symbol-function 'url-retrieve)
                     (lambda (&rest _)
                       (ert-fail "Cached analysis should not use the network")))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) buffer)))
            (with-temp-buffer
              (samskritam-analyze-text text)))
          (with-current-buffer "*Samskritam Grammar*"
            (should (string-match-p "Analysis generated by the DharmaMitra API[.]"
                                    (buffer-string)))
            (should (equal (plist-get
                            (car (plist-get samskritam-analysis-data :tokens))
                            :lemma)
                           "rāma"))))
      (remhash cache-key samskritam--analysis-cache)
      (let ((buffer (get-buffer "*Samskritam Grammar*")))
        (when buffer
          (kill-buffer buffer))))))

(ert-deftest samskritam-analysis-request-is-asynchronous-and-structured ()
  (let ((samskritam-dharmamitra-confirm-before-send nil)
        (samskritam-dharmamitra-endpoint "https://example.test/tagging/")
        request-method request-headers request-data callback callback-args
        (request-buffer (generate-new-buffer " *samskritam-request-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url cb cbargs &rest _)
                     (setq request-method url-request-method
                           request-headers url-request-extra-headers
                           request-data url-request-data
                           callback cb
                           callback-args cbargs)
                     request-buffer))
                  ((symbol-function 'run-at-time)
                   (lambda (&rest _) nil))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) buffer)))
          (with-temp-buffer
            (insert "rāmo gacchati")
            (samskritam-analyze-text (buffer-string)))
          (let ((payload
                 (json-parse-string
                  (decode-coding-string request-data 'utf-8)
                  :object-type 'alist :array-type 'list)))
            (should (equal request-method "POST"))
            (should (equal (cdr (assoc "Content-Type" request-headers))
                           "application/json; charset=utf-8"))
            (should (equal (alist-get 'texts payload)
                           '("rāmo gacchati")))
            (should (equal (alist-get 'grammar_type payload) "western"))
            (should (eq callback
                        #'samskritam--analysis-response-callback))
            (should (= (length callback-args) 4))
            (should (eq (nth 2 callback-args) 'iast))
            (should (consp (nth 3 callback-args)))))
      (when (buffer-live-p request-buffer)
        (kill-buffer request-buffer))
      (let ((buffer (get-buffer "*Samskritam Grammar*")))
        (when buffer
          (kill-buffer buffer))))))

(ert-deftest samskritam-analysis-normalizes-devanagari-request ()
  (let ((samskritam-dharmamitra-confirm-before-send nil)
        request-data callback-args
        (request-buffer (generate-new-buffer
                         " *samskritam-devanagari-request-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (_url _callback cbargs &rest _)
                     (setq request-data url-request-data
                           callback-args cbargs)
                     request-buffer))
                  ((symbol-function 'run-at-time)
                   (lambda (&rest _) nil))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) buffer)))
          (with-temp-buffer
            (samskritam-analyze-text "रामो वनं गच्छति"))
          (let ((payload
                 (json-parse-string
                  (decode-coding-string request-data 'utf-8)
                  :object-type 'alist :array-type 'list)))
            (should (equal (alist-get 'texts payload)
                           '("rāmo vanaṃ gacchati")))
            (should (eq (nth 2 callback-args) 'devanagari))))
      (when (buffer-live-p request-buffer)
        (kill-buffer request-buffer))
      (let ((buffer (get-buffer "*Samskritam Grammar*")))
        (when buffer
          (kill-buffer buffer))))))

(ert-deftest samskritam-analysis-refresh-uses-current-settings ()
  (let* ((samskritam--analysis-cache (make-hash-table :test #'equal))
         (samskritam-dharmamitra-confirm-before-send nil)
         (samskritam-dharmamitra-grammar-style "western")
         (old-key (samskritam--analysis-cache-key "rāmaḥ"))
         sent-key)
    (puthash old-key 'old-analysis samskritam--analysis-cache)
    (with-temp-buffer
      (samskritam-analysis-mode)
      (setq samskritam-analysis-source-text "rāmaḥ"
            samskritam--analysis-cache-key old-key
            samskritam-dharmamitra-grammar-style "indic")
      (cl-letf (((symbol-function 'samskritam--start-analysis-request)
                 (lambda (_buffer _text key) (setq sent-key key))))
        (samskritam-analysis-refresh))
      (should (equal sent-key (samskritam--analysis-cache-key "rāmaḥ")))
      (should (equal samskritam--analysis-cache-key sent-key))
      (should (eq (gethash old-key samskritam--analysis-cache) 'old-analysis)))))

(ert-deftest samskritam-analysis-refresh-enforces-character-limit ()
  (with-temp-buffer
    (samskritam-analysis-mode)
    (setq samskritam-analysis-source-text "rāmaḥ")
    (let ((samskritam-dharmamitra-max-characters 2))
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (&rest _) (ert-fail "Oversize request sent"))))
        (should-error (samskritam-analysis-refresh) :type 'user-error)))))

(ert-deftest samskritam-analysis-killing-buffer-cleans-up-request ()
  (let ((result (generate-new-buffer " *samskritam-result*"))
        (request (generate-new-buffer " *samskritam-request*"))
        timer)
    (unwind-protect
        (progn
          (with-current-buffer result
            (samskritam-analysis-mode)
            (setq timer (run-at-time 3600 nil #'ignore)
                  samskritam--analysis-timeout-timer timer
                  samskritam--analysis-request-buffer request))
          (kill-buffer result)
          (should-not (buffer-live-p request))
          (should-not (memq timer timer-list)))
      (when (timerp timer) (cancel-timer timer))
      (when (buffer-live-p result) (kill-buffer result))
      (when (buffer-live-p request) (kill-buffer request)))))

(ert-deftest samskritam-analysis-response-renders-and-caches-with-credit ()
  (let ((samskritam--analysis-cache (make-hash-table :test #'equal))
        (result (generate-new-buffer " *samskritam-result*"))
        (request (generate-new-buffer " *samskritam-request*"))
        (key (samskritam--analysis-cache-key "रामः")))
    (unwind-protect
        (progn
          (with-current-buffer result
            (samskritam-analysis-mode)
            (setq samskritam-analysis-source-text "रामः"
                  samskritam--analysis-request-buffer request))
          (with-current-buffer request
            (insert "HTTP/1.1 200 OK\r\n\r\n"
                    "[{\"grammatical_analysis\":[{\"unsandhied\":\"rāmaḥ\","
                    "\"lemma\":\"rāma\",\"tag\":\"Nominative\"}]}]")
            (setq-local url-http-response-status 200)
            (samskritam--analysis-response-callback nil result key 'devanagari))
          (should-not (buffer-live-p request))
          (with-current-buffer result
            (should (equal samskritam-analysis-data
                           (gethash key samskritam--analysis-cache)))
            (should (string-match-p "रामः" (buffer-string)))
            (should (string-match-p "Analysis generated by the DharmaMitra API[.]"
                                    (buffer-string)))
            (should-not samskritam--analysis-request-buffer)))
      (when (buffer-live-p result) (kill-buffer result))
      (when (buffer-live-p request) (kill-buffer request)))))

(ert-deftest samskritam-analysis-rejects-http-and-malformed-responses ()
  (dolist (case '((429 "[]" "HTTP 429")
                  (200 "not json" "Could not read DharmaMitra response")))
    (let ((samskritam--analysis-cache (make-hash-table :test #'equal))
          (result (generate-new-buffer " *samskritam-result*"))
          (request (generate-new-buffer " *samskritam-request*")))
      (unwind-protect
          (progn
            (with-current-buffer result
              (samskritam-analysis-mode)
              (setq samskritam--analysis-request-buffer request))
            (with-current-buffer request
              (insert "HTTP/1.1 response\r\n\r\n" (nth 1 case))
              (setq-local url-http-response-status (car case))
              (samskritam--analysis-response-callback nil result 'key 'iast))
            (with-current-buffer result
              (should (string-match-p (nth 2 case) (buffer-string)))
              (should-not samskritam-analysis-data))
            (should (= 0 (hash-table-count samskritam--analysis-cache)))
            (should-not (buffer-live-p request)))
        (when (buffer-live-p result) (kill-buffer result))
        (when (buffer-live-p request) (kill-buffer request))))))

(ert-deftest samskritam-analysis-ignores-stale-response ()
  (let ((samskritam--analysis-cache (make-hash-table :test #'equal))
        (result (generate-new-buffer " *samskritam-result*"))
        (request (generate-new-buffer " *samskritam-stale-request*")))
    (unwind-protect
        (progn
          (with-current-buffer result
            (samskritam-analysis-mode)
            (samskritam--render-analysis-loading result "current passage"))
          (with-current-buffer request
            (samskritam--analysis-response-callback nil result 'old-key 'iast))
          (with-current-buffer result
            (should (string-match-p "current passage" (buffer-string))))
          (should-not (buffer-live-p request))
          (should (= 0 (hash-table-count samskritam--analysis-cache))))
      (when (buffer-live-p result) (kill-buffer result))
      (when (buffer-live-p request) (kill-buffer request)))))

(ert-deftest samskritam-save-settings-persists-exposed-values ()
  (let ((samskritam-default-dictionary "MW")
        (samskritam-keymap-prefix "C-c C-s")
        (samskritam-translation-language "en")
        (samskritam-dharmamitra-grammar-style "western")
        saved)
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (symbol value &optional _comment)
                 (push (cons symbol value) saved))))
      (samskritam--save-settings))
    (should (equal saved
                   '((samskritam-dharmamitra-grammar-style . "western")
                     (samskritam-translation-language . "en")
                     (samskritam-keymap-prefix . "C-c C-s")
                     (samskritam-default-dictionary . "MW"))))))

(ert-deftest samskritam-fetch-definition-uses-network-timeout ()
  (let ((samskritam-ambuda-dict-choices '(("Test" . "test")))
        (samskritam-network-timeout 7)
        request-args)
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (&rest args)
                     (setq request-args args)
                     nil)))
          (should-not (samskritam--fetch-definition "rama" "Test"))
          (should (equal (nth 3 request-args) 7)))
      (let ((buffer (get-buffer "*Test*")))
        (when buffer
          (kill-buffer buffer))))))

(ert-deftest samskritam-analysis-handles-http-redirect-response ()
  (let ((samskritam--analysis-cache (make-hash-table :test #'equal))
        (samskritam-dharmamitra-confirm-before-send nil)
        (initial-buffer (generate-new-buffer " *samskritam-initial*"))
        (redirect-buffer (generate-new-buffer " *samskritam-redirect*"))
        captured-callback captured-args)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'url-retrieve)
                     (lambda (_url cb cbargs &rest _)
                       (setq captured-callback cb
                             captured-args cbargs)
                       initial-buffer))
                    ((symbol-function 'run-at-time)
                     (lambda (&rest _) nil))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) buffer)))
            (with-temp-buffer
              (samskritam-analyze-text "rāmaḥ")))
          (kill-buffer initial-buffer)
          (with-current-buffer redirect-buffer
            (insert "HTTP/1.1 200 OK\r\n\r\n"
                    "[{\"grammatical_analysis\":[{\"unsandhied\":\"rāmaḥ\","
                    "\"lemma\":\"rāma\",\"tag\":\"Nominative\"}]}]")
            (setq-local url-http-response-status 200)
            (apply captured-callback nil captured-args))
          (should-not (buffer-live-p redirect-buffer))
          (with-current-buffer "*Samskritam Grammar*"
            (should samskritam-analysis-data)
            (should (string-match-p "rāmaḥ" (buffer-string)))
            (should-not samskritam--analysis-request-id)))
      (when (buffer-live-p initial-buffer) (kill-buffer initial-buffer))
      (when (buffer-live-p redirect-buffer) (kill-buffer redirect-buffer))
      (let ((buf (get-buffer "*Samskritam Grammar*")))
        (when buf (kill-buffer buf))))))

(ert-deftest samskritam-analysis-handles-synchronous-callback ()
  (let ((samskritam--analysis-cache (make-hash-table :test #'equal))
        (samskritam-dharmamitra-confirm-before-send nil)
        (request-buffer (generate-new-buffer " *samskritam-sync*"))
        timer-armed)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'url-retrieve)
                     (lambda (_url cb cbargs &rest _)
                       (with-current-buffer request-buffer
                         (insert "HTTP/1.1 200 OK\r\n\r\n"
                                 "[{\"grammatical_analysis\":[{\"unsandhied\":\"rāmaḥ\","
                                 "\"lemma\":\"rāma\",\"tag\":\"Nominative\"}]}]")
                         (setq-local url-http-response-status 200)
                         (apply cb nil cbargs))
                       request-buffer))
                    ((symbol-function 'run-at-time)
                     (lambda (&rest _) (setq timer-armed t) nil))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) buffer)))
            (with-temp-buffer
              (samskritam-analyze-text "rāmaḥ")))
          (should-not timer-armed)
          (should-not (buffer-live-p request-buffer))
          (with-current-buffer "*Samskritam Grammar*"
            (should samskritam-analysis-data)
            (should-not samskritam--analysis-request-id)
            (should-not samskritam--analysis-request-buffer)))
      (when (buffer-live-p request-buffer) (kill-buffer request-buffer))
      (let ((buf (get-buffer "*Samskritam Grammar*")))
        (when buf (kill-buffer buf))))))

(ert-deftest samskritam-analysis-cancel-and-timeout-never-prompt-with-process ()
  (dolist (mode '(cancel timeout))
    (let* ((result (generate-new-buffer " *samskritam-result*"))
           (request (generate-new-buffer " *samskritam-proc-req*"))
           (proc (make-pipe-process :name "samskritam-test-proc"
                                    :buffer request
                                    :noquery nil))
           (request-id (cons nil nil))
           (kill-buffer-query-functions
            (list #'process-kill-buffer-query-function)))
      (unwind-protect
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (&rest _)
                       (ert-fail "Stopping an analysis request must not prompt"))))
            (set-process-query-on-exit-flag proc t)
            (with-current-buffer result
              (samskritam-analysis-mode)
              (setq samskritam--analysis-request-id request-id
                    samskritam--analysis-request-buffer request)
              (if (eq mode 'cancel)
                  (samskritam-cancel-analysis)
                (samskritam--analysis-timeout result request-id)))
            (should-not (buffer-live-p request))
            (should-not (process-live-p proc)))
        (when (process-live-p proc)
          (set-process-query-on-exit-flag proc nil)
          (delete-process proc))
        (let ((kill-buffer-query-functions nil))
          (when (buffer-live-p request) (kill-buffer request))
          (when (buffer-live-p result) (kill-buffer result)))))))

(ert-deftest samskritam-analysis-does-not-create-buffer-on-declined-confirmation ()
  (let ((samskritam-dharmamitra-confirm-before-send t)
        (samskritam--dharmamitra-session-approved nil))
    (let ((existing (get-buffer "*Samskritam Grammar*")))
      (when existing (kill-buffer existing)))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (with-temp-buffer
        (should-error (samskritam-analyze-text "rāmaḥ") :type 'user-error)))
    (should-not (get-buffer "*Samskritam Grammar*"))))

(ert-deftest samskritam-analysis-open-source-validates-and-disambiguates-urls ()
  (let ((buffer (generate-new-buffer " *samskritam-source-test*"))
        (data '(:tokens
                ((:form "rāmaḥ" :lemma "rāma" :tag "Nominative"
                  :sources ((:source "MW" :url "https://example.test/1")
                            (:source "MW" :url "https://example.test/2")
                            (:source "" :url "https://example.test/3")
                            (:source "Bad" :url "file:///etc/passwd"))))
                :notices nil))
        seen-choices opened-url)
    (unwind-protect
        (with-current-buffer buffer
          (samskritam-analysis-mode)
          (setq samskritam-analysis-source-text "rāmaḥ")
          (samskritam--render-analysis buffer data)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt choices &rest _)
                       (setq seen-choices choices)
                       (caadr choices)))
                    ((symbol-function 'browse-url)
                     (lambda (url) (setq opened-url url))))
            (samskritam-analysis-open-source))
          (should (= (length seen-choices) 3))
          (should (equal opened-url "https://example.test/2"))
          (should (assoc "https://example.test/3" seen-choices)))
      (kill-buffer buffer))))

(ert-deftest samskritam-analysis-lookup-lemma-trims-compound-hyphen ()
  (let ((buffer (generate-new-buffer " *samskritam-lemma-test*"))
        (data '(:tokens
                ((:form "धर्म-" :lemma "धर्म-" :tag "Compound" :sources nil))
                :notices nil))
        fetched-word)
    (unwind-protect
        (with-current-buffer buffer
          (samskritam-analysis-mode)
          (setq samskritam-analysis-source-text "धर्मक्षेत्रे")
          (samskritam--render-analysis buffer data)
          (cl-letf (((symbol-function 'samskritam--fetch-definition)
                     (lambda (word _dict) (setq fetched-word word) nil))
                    ((symbol-function 'samskritam--display-dictionary-buffer)
                     #'ignore))
            (samskritam-analysis-lookup-lemma))
          (should (equal fetched-word "धर्म"))
          (goto-char (point-min))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _)
                       (ert-fail "Should check token before prompting"))))
            (should-error (samskritam-analysis-choose-dictionary)
                          :type 'user-error)))
      (kill-buffer buffer))))

(ert-deftest samskritam-analysis-rejects-object-error-response ()
  (should-error
   (samskritam--normalize-dharmamitra-response '((detail . "Bad request")))
   :type 'error))

(ert-deftest samskritam-quit-dictionary-buffer-safe-when-sole-window ()
  (let ((source (generate-new-buffer " *samskritam-src*"))
        (dict (generate-new-buffer "*MW-test*")))
    (unwind-protect
        (with-current-buffer dict
          (samskritam-dictionary-mode)
          (let ((samskritam-dictionary-window (selected-window))
                (samskritam-original-window (selected-window))
                (samskritam-original-buffer source)
                (samskritam-original-position 1))
            (cl-letf (((symbol-function 'one-window-p) (lambda (&rest _) t)))
              (samskritam--quit-dictionary-buffer))
            (should-not samskritam-dictionary-window)))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p dict) (kill-buffer dict)))))

;;; samskritam-test.el ends here
