;;; test-telega-bot-alert.el --- ERT tests for telega-bot-alert.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'telega-bot-alert)

(ert-deftest telega-bot-alert/register-and-unregister-target ()
  "Test target registration and lookup by name."
  (let ((telega-bot-alert-targets nil))
    (telega-bot-alert-register-target :name "personal" :bot 'some-bot :chat-id 111)
    (should (telega-bot-alert-get-target "personal"))
    (should (equal (telega-bot-alert-target-chat-id
                    (telega-bot-alert-get-target "personal"))
                   111))

    (telega-bot-alert-unregister-target "personal")
    (should-not (telega-bot-alert-get-target "personal"))))

(ert-deftest telega-bot-alert/delivers-to-all-registered-targets-by-default ()
  "Test alert fan-out and safe formatting without Markdown asterisk wrapping."
  (let* ((telega-bot-registry nil)
         (telega-bot-alert-targets nil)
         (telega-bot-alert-default-targets nil)
         (bot-a (telega-bot-create :name "bot-a" :active t))
         (bot-b (telega-bot-create :name "bot-b" :active t))
         (sent nil))
    (ignore bot-a bot-b)
    (telega-bot-alert-register-target :name "a" :bot "bot-a" :chat-id 1)
    (telega-bot-alert-register-target :name "b" :bot "bot-b" :chat-id 2)
    (cl-letf (((symbol-function 'telega-bot-send-long-response)
               (lambda (text &rest args)
                 (push (list text (map-elt args :bot) (map-elt args :chat-id)) sent))))
      (alert "Build finished" :style 'telega-bot :title "*compilation*" :category 'builder))
    (should (= (length sent) 2))
    (should (seq-find (lambda (call) (equal (telega-bot-name (cadr call)) "bot-a")) sent))
    (should (seq-find (lambda (call) (equal (telega-bot-name (cadr call)) "bot-b")) sent))
    (should (seq-every-p (lambda (call)
                           (and (string-match-p "^\\*compilation\\* (builder)\nBuild finished$"
                                                (car call))
                                (not (string-match-p "\\*\\*compilation\\*\\*" (car call)))))
                         sent))))

(ert-deftest telega-bot-alert/delivers-only-to-requested-targets ()
  "Test `:data (:targets ...)' restricts delivery to the named targets."
  (let* ((telega-bot-registry nil)
         (telega-bot-alert-targets nil)
         (telega-bot-alert-default-targets nil)
         (bot-a (telega-bot-create :name "bot-a" :active t))
         (bot-b (telega-bot-create :name "bot-b" :active t))
         (sent nil))
    (ignore bot-a bot-b)
    (telega-bot-alert-register-target :name "a" :bot "bot-a" :chat-id 1)
    (telega-bot-alert-register-target :name "b" :bot "bot-b" :chat-id 2)
    (cl-letf (((symbol-function 'telega-bot-send-long-response)
               (lambda (text &rest args)
                 (push (list text (map-elt args :bot)
                             (map-elt args :chat-id)
                             (map-elt args :disable-notification))
                       sent))))
      (telega-bot-alert "Deploy failed" :title "CI" :severity 'high :targets '("b")))
    (should (= (length sent) 1))
    (should (equal (telega-bot-name (nth 1 (car sent))) "bot-b"))
    (should (string-prefix-p "[HIGH] CI" (car (car sent))))
    (should-not (nth 3 (car sent)))))

(ert-deftest telega-bot-alert/severity-filtering-and-silent-low ()
  "Test `telega-bot-alert-min-severity' filtering and silent low severity."
  (let* ((telega-bot-registry nil)
         (telega-bot-alert-targets nil)
         (bot (telega-bot-create :name "bot-a" :active t))
         (sent nil))
    (ignore bot)
    (telega-bot-alert-register-target :name "a" :bot "bot-a" :chat-id 1)
    (cl-letf (((symbol-function 'telega-bot-send-long-response)
               (lambda (text &rest args)
                 (push (list text (map-elt args :disable-notification)) sent))))
      ;; Default min-severity is 'normal: 'low is suppressed
      (let ((telega-bot-alert-min-severity 'normal))
        (telega-bot-alert "Minor" :title "Info" :severity 'low)
        (should (null sent)))
      ;; When min-severity is 'low, 'low sends silently
      (let ((telega-bot-alert-min-severity 'low))
        (telega-bot-alert "Minor" :title "Info" :severity 'low)
        (should (= (length sent) 1))
        (should (string-prefix-p "[LOW] Info" (car (car sent))))
        (should (eq (cadr (car sent)) t))))))

(ert-deftest telega-bot-alert/skips-inactive-or-missing-targets-cleanly ()
  "Test inactive bots, unregistered bots, and empty targets do not error."
  (let* ((telega-bot-registry nil)
         (telega-bot-alert-targets nil)
         (inactive-bot (telega-bot-create :name "dead" :active nil))
         (sent nil))
    (ignore inactive-bot)
    (cl-letf (((symbol-function 'telega-bot-send-long-response)
               (lambda (&rest args) (push args sent))))
      ;; Empty targets
      (telega-bot-alert "No targets" :title "CI")
      (should (null sent))

      ;; Inactive bot and unregistered bot
      (telega-bot-alert-register-target :name "dead" :bot "dead" :chat-id 1)
      (telega-bot-alert-register-target :name "missing" :bot "nope" :chat-id 2)
      (telega-bot-alert "Still quiet" :title "CI")
      (should (null sent)))))

(ert-deftest telega-bot-alert/install-rule-preserves-continue ()
  "Test `telega-bot-alert-install-rule' configures `alert-internal-configuration'."
  (let ((alert-internal-configuration nil)
        (alert-user-configuration nil))
    (telega-bot-alert-install-rule :category 'builder)
    (telega-bot-alert-install-rule :category 'agent :targets '("a"))
    (should (= (length alert-internal-configuration) 2))
    (let ((rule-targeted (car alert-internal-configuration))
          (rule-default (cadr alert-internal-configuration)))
      (should (eq (nth 1 rule-default) 'telega-bot))
      (should (eq (alist-get :continue (nth 2 rule-default)) t))
      (should (eq (nth 1 rule-targeted) 'telega-bot:a))
      (should (eq (alist-get :continue (nth 2 rule-targeted)) t)))))

(provide 'test-telega-bot-alert)
;;; test-telega-bot-alert.el ends here
