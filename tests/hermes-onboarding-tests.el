;;; hermes-onboarding-tests.el --- Tests for hermes-onboarding  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)

(let ((root (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path (expand-file-name "lisp" root)))

(require 'hermes-onboarding)

;;; Group 1: provider model (pure)

(defun hermes-onboarding-test--api-key-provider ()
  "Return a connectable API-key skeleton provider row."
  '((slug . "deepseek") (name . "DeepSeek")
    (auth_type . "api_key") (key_env . "DEEPSEEK_API_KEY")))

(ert-deftest hermes-onboarding-unauthed-p-accepts-unauthed-rejects-authed ()
  (should (hermes-onboarding--unauthed-p
           (hermes-onboarding-test--api-key-provider)))
  (should-not (hermes-onboarding--unauthed-p
               '((slug . "openai") (name . "OpenAI") (authenticated . t)))))

(ert-deftest hermes-onboarding-unauthed-providers-offers-only-api-key-rows ()
  "Only unauthenticated rows classified as API-key providers are offered."
  (let ((result '((providers . (((slug . "openai") (authenticated . t))
                                ((slug . "deepseek") (auth_type . "api_key")
                                 (key_env . "DEEPSEEK_API_KEY"))
                                ((slug . "nous") (auth_type . "oauth_device_code")
                                 (key_env . "")))))))
    (should (equal (mapcar (lambda (p) (hermes-transport--get p 'slug))
                           (hermes-onboarding--unauthed-providers result))
                   '("deepseek")))))

;;; Group 2: interaction

(ert-deftest hermes-onboarding-choose-provider-errors-when-none-connectable ()
  (should-error (hermes-onboarding--choose-provider
                 '((providers . (((slug . "openai") (authenticated . t))))))
                :type 'user-error))

(ert-deftest hermes-onboarding-read-key-rejects-empty ()
  (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "")))
    (should-error (hermes-onboarding--read-key
                   (hermes-onboarding-test--api-key-provider))
                  :type 'user-error)))

;;; Group 3: connect flow

(ert-deftest hermes-onboarding-connect-provider-saves-the-chosen-key ()
  "The command fetches options, picks a provider, reads its key, and saves it."
  (let* (saved-slug saved-key connected
         (hermes-onboarding-auth-changed-function
          (lambda () (setq connected t)))
         (hermes-dashboard-transport--model-options-cache nil))
    (cl-letf (((symbol-function 'hermes-browser--with-client)
               (lambda (fn) (funcall fn 'fake-client #'ignore)))
              ((symbol-function 'hermes-dashboard-transport-model-options)
               (lambda (_client &rest args)
                 (funcall (plist-get args :resolve)
                          (hermes-onboarding-test--api-key-provider-result))))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _) (caar collection)))
              ((symbol-function 'read-passwd) (lambda (&rest _) "sk-secret"))
              ((symbol-function 'hermes-dashboard-transport-model-save-key)
               (lambda (_client slug key &rest args)
                 (setq saved-slug slug saved-key key)
                 (funcall (plist-get args :resolve)
                          '((provider . ((slug . "deepseek") (name . "DeepSeek")))))))
              ((symbol-function 'message) #'ignore))
      (hermes-onboarding-connect-provider)
      (should (equal saved-slug "deepseek"))
      (should (equal saved-key "sk-secret"))
      (should connected))))

(defun hermes-onboarding-test--api-key-provider-result ()
  "Return a `model.options' result carrying one connectable provider."
  `((providers . (,(hermes-onboarding-test--api-key-provider)))))


;;; Owned command and recovery regressions

(ert-deftest hermes-onboarding-key-delayed-lookup-retires-owner ()
  "Late catalogue replies cannot prompt or save for a retired origin."
  (dolist (retirement '(current kill mode replace instance client rejection))
    (let* ((origin (generate-new-buffer " *key owner*"))
           (request (hermes--promise-make))
           (client (make-hermes-dashboard-transport-client :generation 1))
           (prompts 0) (changed 0) saved messages)
      (unwind-protect
          (cl-letf (((symbol-function 'hermes-browser--with-client)
                     (lambda (fn) (funcall fn client #'ignore)))
                    ((symbol-function 'hermes-dashboard-transport-model-options-cached)
                     (lambda (_client &rest args)
                       (hermes--promise-subscribe
                        request (plist-get args :resolve) (plist-get args :reject))))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt collection &rest _)
                       (cl-incf prompts) (caar collection)))
                    ((symbol-function 'read-passwd)
                     (lambda (&rest _) (cl-incf prompts) " literal-key "))
                    ((symbol-function 'hermes-dashboard-transport-model-save-key)
                     (lambda (owner slug key &rest args)
                       (setq saved (list owner slug key))
                       (funcall (plist-get args :resolve)
                                '((provider . ((name . "DeepSeek")))))))
                    ((symbol-function 'hermes-onboarding--auth-changed)
                     (lambda () (cl-incf changed)))
                    ((symbol-function 'message)
                     (lambda (&rest args) (push args messages))))
            (with-current-buffer origin
              (hermes-onboarding-connect-provider)
              (pcase retirement
                ((or 'kill 'rejection) (kill-buffer origin))
                ('mode (text-mode))
                ('replace (hermes-browser--next-request-generation))
                ('instance (setq-local hermes-instance '("other" . "https://other.test")))
                ('client (cl-incf (hermes-dashboard-transport-client-generation client)))))
            (with-temp-buffer
              (if (eq retirement 'rejection)
                  (hermes--promise-reject request "Late catalogue failure")
                (hermes--promise-resolve
                 request (hermes-onboarding-test--api-key-provider-result))))
            (if (eq retirement 'current)
                (progn
                  (should (= prompts 2))
                  (should (equal saved (list client "deepseek" " literal-key ")))
                  (should (= changed 1)))
              (should (= prompts 0))
              (should-not saved)
              (should (= changed 0))
              (should-not messages)))
        (when (buffer-live-p origin) (kill-buffer origin))))))

(ert-deftest hermes-onboarding-key-recursive-prompts-retire-owner ()
  "Provider and secret prompts must not lend consent to a replaced view."
  (dolist (stage '(provider secret))
    (with-temp-buffer
      (let ((origin (current-buffer)) (prompts 0)
            (lookup (hermes--promise-make)) saved)
        (cl-letf (((symbol-function 'hermes-browser--with-client)
                   (lambda (fn) (funcall fn 'client #'ignore)))
                  ((symbol-function 'hermes-dashboard-transport-model-options-cached)
                   (lambda (_client &rest args)
                     (hermes--promise-subscribe
                      lookup (plist-get args :resolve) (plist-get args :reject))))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt collection &rest _)
                     (when (eq stage 'provider)
                       (with-current-buffer origin
                         (hermes-browser--next-request-generation)))
                     (caar collection)))
                  ((symbol-function 'read-passwd)
                   (lambda (&rest _)
                     (cl-incf prompts)
                     (with-current-buffer origin
                       (hermes-browser--next-request-generation))
                     "synthetic-key"))
                  ((symbol-function 'hermes-dashboard-transport-model-save-key)
                   (lambda (&rest _) (setq saved t))))
          (hermes-onboarding-connect-provider)
          (with-temp-buffer
            (hermes--promise-resolve
             lookup (hermes-onboarding-test--api-key-provider-result)))
          (should (= prompts (if (eq stage 'secret) 1 0)))
          (should-not saved))))))

(ert-deftest hermes-onboarding-key-save-fences-readiness ()
  "The real save RPC cannot send after its delayed readiness owner retires."
  (dolist (retire '(nil t))
    (with-temp-buffer
      (let* ((ready (hermes--promise-make))
             (lookup (hermes--promise-make))
             (client (make-hermes-dashboard-transport-client
                      :generation 1 :ready-promise ready))
             (hermes-dashboard-transport-request-timeout nil)
             frames
             (hermes-dashboard-transport-websocket-send-function
              (lambda (_socket frame) (push frame frames))))
        (cl-letf (((symbol-function 'hermes-browser--with-client)
                   (lambda (fn) (funcall fn client #'ignore)))
                  ((symbol-function 'hermes-dashboard-transport-model-options-cached)
                   (lambda (_client &rest args)
                     (hermes--promise-subscribe
                      lookup (plist-get args :resolve) (plist-get args :reject))))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt collection &rest _) (caar collection)))
                  ((symbol-function 'read-passwd) (lambda (&rest _) "literal-key")))
          (hermes-onboarding-connect-provider)
          (hermes--promise-resolve lookup
                                   (hermes-onboarding-test--api-key-provider-result))
          (should-not frames)
          (when retire (hermes-browser--next-request-generation))
          (hermes--promise-resolve ready t)
          (if retire (should-not frames)
            (should (= (length frames) 1))
            (let* ((frame (json-parse-string (car frames) :object-type 'alist))
                   (params (alist-get 'params frame)))
              (should (equal (alist-get 'method frame) "model.save_key"))
              (should (equal (alist-get 'slug params) "deepseek"))
              (should (equal (alist-get 'api_key params) "literal-key")))))))))

;;; Real acquisition and wire boundaries

(ert-deftest hermes-onboarding-key-public-acquisition-keeps-source-owner ()
  "Resolve endpoints without shadowing owners across prompts and RPCs."
  (dolist (setup '(legacy default owned named))
    (dolist (retire (if (eq setup 'named)
                        '(nil instance provider secret)
                      '(nil provider secret)))
      (with-temp-buffer
        (let* ((origin (current-buffer))
               (endpoint '("chosen" . "https://chosen.example"))
               (hermes-instances
                (pcase setup
                  ('legacy nil)
                  ('named (list '("other" . "https://other.example") endpoint))
                  (_ (list endpoint))))
               (hermes-dashboard-transport-url "https://chosen.example")
               (client (make-hermes-dashboard-transport-client
                        :generation 1 :base-url "https://chosen.example"
                        :ready-promise (hermes--promise-resolved t)))
               (hermes-dashboard-transport--model-options-cache nil)
               (hermes-dashboard-transport-request-timeout nil)
               frames
               (hermes-dashboard-transport-websocket-send-function
                (lambda (_socket text)
                  (push (json-parse-string text :object-type 'alist) frames)))
               (completing-read-function
                (lambda (prompt _collection &rest _)
                  (let ((selection (equal prompt "Hermes instance: ")))
                    (when (eq retire (if selection 'instance 'provider))
                      (with-current-buffer origin
                        (setq-local hermes-instance
                                    '("replacement" . "https://other.example"))))
                    (if selection "chosen" "DeepSeek"))))
               (releases 0) (secrets 0) acquired)
          (when (eq setup 'owned) (setq-local hermes-instance endpoint))
          (let ((source hermes-instance))
            (cl-letf (((symbol-function 'hermes-browser--existing-client) #'ignore)
                      ((symbol-function 'hermes-dashboard-transport-acquire)
                       (lambda (&rest _)
                         (setq acquired hermes-dashboard-transport-url)
                         client))
                      ((symbol-function 'hermes-dashboard-transport-release)
                       (lambda (owner)
                         (should (eq owner client))
                         (cl-incf releases)))
                      ((symbol-function 'read-passwd)
                       (lambda (&rest _)
                         (cl-incf secrets)
                         (when (eq retire 'secret)
                           (with-current-buffer origin
                             (setq-local hermes-instance
                                         '("replacement" . "https://other.example"))))
                         " literal-key ")))
              (call-interactively #'hermes-onboarding-connect-provider)
              (should (equal acquired "https://chosen.example"))
              (if (and (eq setup 'named) (eq retire 'instance))
                  (should-not frames)
                (should (equal (alist-get 'method (car frames)) "model.options"))
                (hermes-dashboard-transport--handle-frame
                 client `((jsonrpc . "2.0") (id . ,(alist-get 'id (car frames)))
                          (result . ,(hermes-onboarding-test--api-key-provider-result))))
                (if (memq retire '(provider secret))
                    (progn
                      (should (= (length frames) 1))
                      (should (= secrets (if (eq retire 'secret) 1 0))))
                  (should (= (length frames) 2))
                  (should (= secrets 1))
                  (should (eq hermes-instance source))
                  (should (equal (alist-get 'method (car frames)) "model.save_key"))
                  (should (equal (alist-get 'params (car frames))
                                 '((slug . "deepseek") (api_key . " literal-key "))))
                  (hermes-dashboard-transport--handle-frame
                   client `((jsonrpc . "2.0") (id . ,(alist-get 'id (car frames)))
                            (result . ((provider . ((name . "DeepSeek")))))))))
              (should (= releases 1)))))))))

(provide 'hermes-onboarding-tests)
;;; hermes-onboarding-tests.el ends here
