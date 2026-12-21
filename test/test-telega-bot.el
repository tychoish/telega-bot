;;; test-telega-bot.el --- ERT tests for telega-bot.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'telega-bot)

(ert-deftest telega-bot/registry-and-creation ()
  "Test that bot creation automatically registers in `telega-bot-registry'."
  (let ((telega-bot-registry nil))
    (let ((bot (telega-bot-create :name "AutoBot" :token "tok-123")))
      (should (string-equal (telega-bot-name bot) "AutoBot"))
      (should (eq (telega-bot-get "AutoBot") bot))
      (should (eq (telega-bot-get 'AutoBot) bot))
      (should (eq (map-elt telega-bot-registry "AutoBot") bot))

      (telega-bot-unregister "AutoBot")
      (should-not (telega-bot-get "AutoBot")))))

(ert-deftest telega-bot/register-handler-macro ()
  "Test the `telega-bot-register-handler' macro across all operations."
  (let ((telega-bot-registry nil))
    (let ((bot (telega-bot-create :name "MacroBot" :active t))
          (ran-cmd nil)
          (ran-cb nil)
          (ran-fuzzy nil)
          (ran-fsm nil))
      (telega-bot-register-handler ping-cmd 'MacroBot
        :operation :command
        :pattern "/ping"
        (setq ran-cmd t))

      (telega-bot-register-handler click-btn 'MacroBot
        :operation :callback
        :pattern "click_now"
        :args (&key data)
        (setq ran-cb data))

      (telega-bot-register-handler greet-pat "MacroBot"
        :operation :fuzzymatch
        :pattern "^[Hh]ello"
        :args (&key text)
        (setq ran-fuzzy text))

      (telega-bot-register-handler enter-age 'MacroBot
        :operation :step
        :state ask-age
        :args (&key text)
        (setq ran-fsm text))

      (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                 :message (:id 1 :chat_id 1 :sender_id (:user_id 2)
                                           :content (:@type "messageText" :text (:text "/ping")))))
      (should ran-cmd)

      (cl-letf (((symbol-function 'telega-server--send) (lambda (&rest _args) nil)))
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q1" :chat_id 1 :message_id 1 :sender_user_id 2
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string "click_now" t))))
        (should (equal ran-cb "click_now")))

      (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                 :message (:id 2 :chat_id 1 :sender_id (:user_id 2)
                                           :content (:@type "messageText" :text (:text "Hello friend")))))
      (should (equal ran-fuzzy "Hello friend"))

      (telega-bot-set-state bot 2 1 'ask-age)
      (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                 :message (:id 3 :chat_id 1 :sender_id (:user_id 2)
                                           :content (:@type "messageText" :text (:text "25")))))
      (should (equal ran-fsm "25")))))

(ert-deftest telega-bot/multi-bot-generic-fsm-isolation ()
  "Test generic FSM methods specialized to specific bots in the registry."
  (let ((telega-bot-registry nil))
    (let ((bot-a (telega-bot-create :name "BotA" :active t))
          (bot-b (telega-bot-create :name "BotB" :active t))
          (res-a nil)
          (res-b nil))
      (telega-bot-register-handler step-a 'BotA
        :operation :step
        :state ask-step
        :args (&key text)
        (setq res-a (concat "BotA got: " text)))

      (telega-bot-register-handler step-b 'BotB
        :operation :step
        :state ask-step
        :args (&key text)
        (setq res-b (concat "BotB got: " text)))

      (telega-bot-set-state bot-a 1 100 'ask-step)
      (telega-bot-set-state bot-b 1 200 'ask-step)

      (telega-bot-dispatch bot-a '(:@type "updateNewMessage"
                                   :message (:id 1 :chat_id 100 :sender_id (:user_id 1)
                                             :content (:@type "messageText" :text (:text "Apple")))))
      (should (equal res-a "BotA got: Apple"))
      (should-not res-b)

      (telega-bot-dispatch bot-b '(:@type "updateNewMessage"
                                   :message (:id 2 :chat_id 200 :sender_id (:user_id 1)
                                             :content (:@type "messageText" :text (:text "Banana")))))
      (should (equal res-b "BotB got: Banana")))))

(ert-deftest telega-bot/scoped-response-and-tdlib-payload ()
  "Test scoped `send-response' builds valid TDLib sendMessage payloads."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "ScopedBot" :active t))
         (buf-name "*telega-bot-ScopedBot*")
         (sent-payload nil))
    (when (get-buffer buf-name)
      (kill-buffer buf-name))
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional cb _cmd)
                 (setq sent-payload payload)
                 (when cb (funcall cb '(:id 900)))
                 1)))
      (telega-bot-register-handler hello-cmd 'ScopedBot
        :operation :command
        :pattern "/hello"
        (send-response "Hello there!"))

      (let ((update '(:@type "updateNewMessage"
                      :message (:id 100
                                :chat_id 555
                                :message_thread_id 77
                                :sender_id (:user_id 888)
                                :content (:@type "messageText"
                                          :text (:text "/hello"))))))
        (telega-bot-dispatch bot update))

      (should (equal (plist-get sent-payload :@type) "sendMessage"))
      (should (equal (plist-get sent-payload :chat_id) 555))
      (should (equal (plist-get (plist-get sent-payload :topic_id) :@type)
                     "messageTopicThread"))
      (should (equal (plist-get (plist-get sent-payload :topic_id) :message_thread_id)
                     77))
      (should (equal (plist-get (plist-get (plist-get sent-payload :input_message_content) :text) :text)
                     "Hello there!"))

      (with-current-buffer (get-buffer buf-name)
        (let ((content (buffer-string)))
          (should (string-match-p "Received message: /hello" content))
          (should (string-match-p "Sending reply to chat 555: Hello there!" content))))

      (kill-buffer buf-name))))

(ert-deftest telega-bot/fast-hash-and-fuzzy-command-dispatch ()
  "Test hash map O(1) command matching and fuzzy/case-insensitive matching."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "FastBot" :active t))
         (cmd-called nil))
    (telega-bot-register-handler status-cmd 'FastBot
      :operation :command
      :pattern "/status"
      :args (&key text)
      (setq cmd-called text))

    (telega-bot-dispatch bot '(:@type "updateNewMessage"
                               :message (:id 1
                                         :chat_id 1
                                         :sender_id (:user_id 2)
                                         :content (:@type "messageText"
                                                   :text (:text "/status")))))
    (should (equal cmd-called "/status"))

    (setq cmd-called nil)
    (telega-bot-dispatch bot '(:@type "updateNewMessage"
                               :message (:id 2
                                         :chat_id 1
                                         :sender_id (:user_id 2)
                                         :content (:@type "messageText"
                                                   :text (:text "/status@FastBot check")))))
    (should (equal cmd-called "/status@FastBot check"))

    (setq cmd-called nil)
    (telega-bot-dispatch bot '(:@type "updateNewMessage"
                               :message (:id 3
                                         :chat_id 1
                                         :sender_id (:user_id 2)
                                         :content (:@type "messageText"
                                                   :text (:text "/STATUS")))))
    (should (equal cmd-called "/STATUS"))))

(ert-deftest telega-bot/auto-delete-keyboard-and-false-bool-on-callback ()
  "Test callback auto-answer with `:false' and keyboard removal via `telega-server--send'."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "CbBot" :active t))
         (server-calls nil)
         (cb-ran nil))
    (telega-bot-register-handler approve-cmd 'CbBot
      :operation :callback
      :pattern "action_approve"
      (setq cb-ran t))

    (cl-letf (((symbol-function 'telega-server--send)
               (lambda (payload &optional _cmd)
                 (push payload server-calls))))
      (let ((update `(:@type "updateNewCallbackQuery"
                      :id "query_999"
                      :chat_id 123
                      :message_id 456
                      :sender_user_id 789
                      :payload (:@type "callbackQueryPayloadData"
                                :data ,(base64-encode-string "action_approve" t)))))
        (telega-bot-dispatch bot update)))

    (should cb-ran)
    (let ((answer (cl-find-if (lambda (call)
                                (string-equal (map-elt call :@type) "answerCallbackQuery"))
                              server-calls))
          (delete-kb (cl-find-if (lambda (call)
                                   (string-equal (map-elt call :@type) "editMessageReplyMarkup"))
                                 server-calls)))
      (should answer)
      (should (string-equal (map-elt answer :callback_query_id) "query_999"))
      (should (eq (map-elt answer :show_alert) :false))
      (should delete-kb)
      (should (equal (map-elt delete-kb :chat_id) 123))
      (should (equal (map-elt delete-kb :message_id) 456))
      (should (null (map-elt delete-kb :reply_markup))))))

(ert-deftest telega-bot/ask-yes-or-no-interaction ()
  "Test `telega-bot-ask-yes-or-no' emits vector keyboard rows and triggers callbacks."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "YonBot" :active t))
         (yes-triggered nil)
         (no-triggered nil)
         (sent-kb-rows nil))
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional _cb _cmd)
                 (setq sent-kb-rows (map-elt (map-elt payload :reply_markup) :rows))
                 1))
              ((symbol-function 'telega-server--send) (lambda (&rest _args) nil)))
      (telega-bot-ask-yes-or-no "Delete file?"
        :bot bot
        :chat-id 321
        :on-yes (lambda () (setq yes-triggered t))
        :on-no (lambda () (setq no-triggered t)))

      (should (vectorp sent-kb-rows))
      (let* ((btn-row (aref sent-kb-rows 0))
             (yes-btn (aref btn-row 0))
             (no-btn (aref btn-row 1))
             (yes-data (decode-coding-string
                        (base64-decode-string (map-elt (map-elt yes-btn :type) :data)) 'utf-8))
             (no-data (decode-coding-string
                       (base64-decode-string (map-elt (map-elt no-btn :type) :data)) 'utf-8)))
        (should (vectorp btn-row))
        (should (string-equal (map-elt yes-btn :text) "Yes"))
        (should (string-equal (map-elt no-btn :text) "No"))

        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q1" :chat_id 321 :message_id 11 :sender_user_id 1
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string yes-data t))))
        (should yes-triggered)
        (should-not no-triggered)

        (setq yes-triggered nil)
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q2" :chat_id 321 :message_id 11 :sender_user_id 1
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string no-data t))))
        (should no-triggered)
        (should-not yes-triggered)))))

(ert-deftest telega-bot/activation-and-tdlib-hooks-lifecycle ()
  "Test TDLib bot activation, hook registration, and clean teardown."
  (let* ((telega-bot-registry nil)
         (telega-ready-hook nil)
         (telega-chat-pre-message-hook nil)
         (telega-bot--tdlib-callback-installed nil)
         (telega-bot--prior-tdlib-callback-fn nil)
         (bot (telega-bot-create :name "LifecycleBot")))
    (cl-letf (((symbol-function 'telega-server-live-p) (lambda () nil)))
      (telega-bot-activate "LifecycleBot")
      (should-not (telega-bot-active bot))
      (should (memq #'telega-bot--tdlib-on-pre-message telega-chat-pre-message-hook))
      (should telega-bot--tdlib-callback-installed)

      (run-hooks 'telega-ready-hook)
      (should (telega-bot-active bot))

      (telega-bot-deactivate "LifecycleBot")
      (should-not (telega-bot-active bot))
      (should-not (memq #'telega-bot--tdlib-on-pre-message telega-chat-pre-message-hook))
      (should-not telega-bot--tdlib-callback-installed))))

(ert-deftest telega-bot/tdlib-login-uses-checkAuthenticationBotToken ()
  "Test `telega-bot-login' sends `checkAuthenticationBotToken' via `telega-server--send'."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "LoginBot" :token "123:secret"))
         (sent nil))
    (cl-letf (((symbol-function 'telega-server--send)
               (lambda (sexp &optional _cmd)
                 (setq sent sexp))))
      (telega-bot-login bot)
      (should (equal (plist-get sent :@type) "checkAuthenticationBotToken"))
      (should (equal (plist-get sent :token) "123:secret")))))

(ert-deftest telega-bot/no-dynamic-variables-lexical-scoping ()
  "Test that dynamic variables are removed and handlers rely on lexical scope."
  (should-not (boundp 'telega-bot--current-bot))
  (should-not (boundp 'telega-bot--current-chat-id))
  (should-not (boundp 'telega-bot--current-user-id))

  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "LexicalBot" :active t))
         (received-chat nil)
         (received-text nil)
         (received-user nil))
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional _cb _cmd)
                 (setq received-chat (plist-get payload :chat_id)
                       received-text (plist-get (plist-get (plist-get payload :input_message_content) :text) :text))
                 1)))
      (telega-bot-register-handler lex-cmd 'LexicalBot
        :operation :command
        :pattern "/lex"
        :args (&key text user-id)
        (setq received-user user-id)
        (send-response (format "Lexical: %s" text)))

      (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                 :message (:id 42
                                           :chat_id 999
                                           :sender_id (:user_id 777)
                                           :content (:@type "messageText" :text (:text "/lex")))))

      (should (equal received-chat 999))
      (should (equal received-user 777))
      (should (equal received-text "Lexical: /lex")))))

(ert-deftest telega-bot/inline-function-keyboard-buttons ()
  "Test `telega-bot-send-keyboard' auto-registers inline functions and validates 64B."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "KbBot" :active t))
         (yes-triggered nil)
         (sent-kb-rows nil))
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional _cb _cmd)
                 (setq sent-kb-rows (map-elt (map-elt payload :reply_markup) :rows))
                 1))
              ((symbol-function 'telega-server--send) (lambda (&rest _args) nil)))
      (telega-bot-send-keyboard "Proceed?"
        `((("Yes" . ,(lambda (&rest _args) (setq yes-triggered t)))
           ("No" . "kb_static_no")))
        :bot bot
        :chat-id 42)

      (let* ((btn-row (aref sent-kb-rows 0))
             (yes-btn (aref btn-row 0))
             (no-btn (aref btn-row 1))
             (yes-data (decode-coding-string
                        (base64-decode-string (map-elt (map-elt yes-btn :type) :data)) 'utf-8))
             (no-data (decode-coding-string
                       (base64-decode-string (map-elt (map-elt no-btn :type) :data)) 'utf-8)))
        (should (equal no-data "kb_static_no"))
        (should (map-elt (telega-bot-callbacks bot) yes-data))

        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q1" :chat_id 42 :message_id 11 :sender_user_id 1
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string yes-data t))))
        (should yes-triggered)))

    (should-error
     (telega-bot-make-inline-keyboard
      (list (list (cons "TooLong" (make-string 65 ?x))))))))

(ert-deftest telega-bot/authorization-allowlist-and-fail-closed ()
  "Test sender/chat allowlists and fail-closed `require-auth' behavior."
  (let* ((telega-bot-registry nil)
         (closed-bot (telega-bot-create :name "ClosedBot" :require-auth t :active t))
         (auth-bot (telega-bot-create :name "AuthBot"
                                      :require-auth t
                                      :allowed-users '(101)
                                      :allowed-chats '(500)
                                      :active t))
         (ran-closed nil)
         (ran-auth nil)
         (cb-answers nil))
    (telega-bot-register-handler test-cmd 'ClosedBot
      :operation :command :pattern "/test"
      (setq ran-closed t))
    (telega-bot-register-handler test-cmd 'AuthBot
      :operation :command :pattern "/test"
      (setq ran-auth t))
    (telega-bot-register-handler test-cb 'AuthBot
      :operation :callback :pattern "ok"
      (setq ran-auth 'cb))

    ;; Fail closed when require-auth=t and both allowlists are empty
    (telega-bot-dispatch closed-bot '(:@type "updateNewMessage"
                                      :message (:id 1 :chat_id 500 :sender_id (:user_id 101)
                                                :content (:@type "messageText" :text (:text "/test")))))
    (should-not ran-closed)

    ;; Reject wrong user
    (telega-bot-dispatch auth-bot '(:@type "updateNewMessage"
                                    :message (:id 2 :chat_id 500 :sender_id (:user_id 999)
                                              :content (:@type "messageText" :text (:text "/test")))))
    (should-not ran-auth)

    ;; Reject wrong chat
    (telega-bot-dispatch auth-bot '(:@type "updateNewMessage"
                                    :message (:id 3 :chat_id 999 :sender_id (:user_id 101)
                                              :content (:@type "messageText" :text (:text "/test")))))
    (should-not ran-auth)

    ;; Reject unauthorized callback with alert toast
    (cl-letf (((symbol-function 'telega-server--send)
               (lambda (sexp &optional _cmd) (push sexp cb-answers))))
      (telega-bot-dispatch auth-bot `(:@type "updateNewCallbackQuery"
                                      :id "q_unauth" :chat_id 500 :message_id 10 :sender_user_id 999
                                      :payload (:@type "callbackQueryPayloadData"
                                                :data ,(base64-encode-string "ok" t))))
      (should-not ran-auth)
      (should (equal (plist-get (car cb-answers) :text) "Unauthorized"))
      (should (eq (plist-get (car cb-answers) :show_alert) t)))

    ;; Allow matching user and chat
    (telega-bot-dispatch auth-bot '(:@type "updateNewMessage"
                                    :message (:id 4 :chat_id 500 :sender_id (:user_id 101)
                                              :content (:@type "messageText" :text (:text "/test")))))
    (should (eq ran-auth t))))

(ert-deftest telega-bot/chunking-and-long-response ()
  "Test chunk splitting <= 4096 chars, code fence preservation, and document fallback."
  (let* ((fenced (concat "Intro paragraph.\n\n```elisp\n"
                         (mapconcat (lambda (i) (format "(defun fn-%d () %d)" i i))
                                    (number-sequence 1 40)
                                    "\n")
                         "\n```\n\nOutro."))
         (chunks (telega-bot--chunk-text fenced 400)))
    (should (> (length chunks) 1))
    (dolist (chunk chunks)
      (should (<= (length chunk) 4096)))
    (should (string-suffix-p "```" (car chunks)))
    (should (string-prefix-p "```elisp" (cadr chunks))))

  ;; Sequential delivery with keyboard only on the last chunk
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "ChunkBot" :active t))
         (sent nil)
         (final-msg nil)
         (kb (telega-bot-make-inline-keyboard '((("Done" . "done"))))))
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional cb _cmd)
                 (push payload sent)
                 (when cb (funcall cb (list :id (length sent)))))))
      (telega-bot-send-long-response
       (concat (make-string 120 ?a) "\n\n" (make-string 120 ?b))
       :bot bot :chat-id 10 :thread-id 20 :reply-to 5
       :keyboard kb :chunk-limit 150 :document-threshold 1000
       :on-sent (lambda (m) (setq final-msg m)))
      (let ((ordered (nreverse sent)))
        (should (= (length ordered) 2))
        (should (plist-get (nth 0 ordered) :reply_to))
        (should-not (plist-get (nth 0 ordered) :reply_markup))
        (should-not (plist-get (nth 1 ordered) :reply_to))
        (should (equal (plist-get (nth 1 ordered) :reply_markup) kb))
        (should (equal (plist-get final-msg :id) 2))))

    ;; Document upload fallback above threshold
    (setq sent nil)
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional cb _cmd)
                 (push payload sent)
                 (when cb (funcall cb '(:id 99))))))
      (telega-bot-send-long-response
       (make-string 500 ?z)
       :bot bot :chat-id 10 :document-threshold 100)
      (should (= (length sent) 1))
      (should (equal (plist-get (plist-get (car sent) :input_message_content) :@type)
                     "inputMessageDocument"))
      (should (eq (plist-get (plist-get (car sent) :input_message_content)
                             :disable_content_type_detection)
                  :false)))))

(ert-deftest telega-bot/bot-api-transport-polling-and-sending ()
  "Test `bot-api' update normalization, polling cursor, and outbound JSON."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "HttpBot"
                                 :token "bot-tok"
                                 :transport 'bot-api
                                 :active t))
         (http-calls nil)
         (cmd-text nil)
         (reply-id nil))
    (telega-bot-register-handler ask-cmd 'HttpBot
      :operation :command :pattern "/echo"
      :args (&key text reply-to-msg-id)
      (setq cmd-text text
            reply-id reply-to-msg-id)
      (send-response "ack" :reply-to 42))

    (cl-letf (((symbol-function 'telega-bot--http-request)
               (lambda (_b method params &optional cb)
                 (push (list method params) http-calls)
                 (pcase method
                   ("getUpdates"
                    (when cb
                      (funcall cb
                               [(:update_id 50
                                 :message (:message_id 88
                                           :chat (:id 777)
                                           :from (:id 999)
                                           :message_thread_id 12
                                           :reply_to_message (:message_id 41)
                                           :text "/echo hi"))])))
                   ("sendMessage"
                    (when cb
                      (funcall cb '(:message_id 89))))))))
      (telega-bot--http-poll-tick bot)
      (should (equal cmd-text "/echo hi"))
      (should (equal reply-id 41))
      (should (= (telega-bot-poll-offset bot) 51))
      (should-not (telega-bot-polling-in-flight bot))
      (let ((send-call (cl-find-if (lambda (c) (equal (car c) "sendMessage")) http-calls)))
        (should send-call)
        (should (equal (plist-get (cadr send-call) :chat_id) 777))
        (should (equal (plist-get (cadr send-call) :message_thread_id) 12))
        (should (equal (plist-get (plist-get (cadr send-call) :reply_parameters) :message_id)
                       42))))))

(ert-deftest telega-bot/send-response-logs-errors-without-crashing ()
  "Test `telega-bot-send-response' logs transport errors instead of throwing."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "ErrBot" :active t))
         (buf-name "*telega-bot-ErrBot*"))
    (when (get-buffer buf-name) (kill-buffer buf-name))
    (cl-letf (((symbol-function 'telega-chat-get) (lambda (_id) nil))
              ((symbol-function 'telega-server--call)
               (lambda (&rest _) (error "TDLib down"))))
      (should-not (telega-bot-send-response "hi" :bot bot :chat-id 1))
      (with-current-buffer (get-buffer buf-name)
        (should (string-match-p "Send failed for chat 1" (buffer-string))))
      (kill-buffer buf-name))))

(provide 'test-telega-bot)
;;; test-telega-bot.el ends here