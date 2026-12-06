;;; jabber-test-omemo-trust.el --- Tests for jabber-omemo-trust  -*- lexical-binding: t; -*-

;;; Commentary:

;; OMEMO trust management.

;;; Code:

(require 'ert)
(require 'jabber-omemo-trust)

;;; Group 1: trust label mapping

(ert-deftest jabber-test-omemo-trust-label-undecided ()
  "Trust level 0 maps to undecided."
  (should (string= "undecided" (jabber-omemo--trust-label 0))))

(ert-deftest jabber-test-omemo-trust-label-tofu ()
  "Trust level 1 maps to TOFU."
  (should (string= "TOFU" (jabber-omemo--trust-label 1))))

(ert-deftest jabber-test-omemo-trust-label-verified ()
  "Trust level 2 maps to verified."
  (should (string= "verified" (jabber-omemo--trust-label 2))))

(ert-deftest jabber-test-omemo-trust-label-untrusted ()
  "Trust level -1 maps to UNTRUSTED."
  (should (string= "UNTRUSTED" (jabber-omemo--trust-label -1))))

(ert-deftest jabber-test-omemo-trust-label-unknown ()
  "Unknown trust level shows the number."
  (should (string= "unknown(99)" (jabber-omemo--trust-label 99))))

;;; Group 2: fingerprint formatting

(ert-deftest jabber-test-omemo-trust-format-fingerprint ()
  "Fingerprint formats as space-separated uppercase hex pairs."
  (let ((key (unibyte-string #xDE #xAD #xBE #xEF)))
    (should (string= "DE AD BE EF"
                      (jabber-omemo--format-fingerprint key)))))

(ert-deftest jabber-test-omemo-trust-format-fingerprint-empty ()
  "Empty key produces empty string."
  (should (string= "" (jabber-omemo--format-fingerprint ""))))

;;; Group 3: key type stripping

(ert-deftest jabber-test-omemo-trust-strip-key-type ()
  "Strip 0x05 prefix from identity key."
  (let ((key (unibyte-string #x05 #xAB #xCD)))
    (should (equal (unibyte-string #xAB #xCD)
                   (jabber-omemo-trust--strip-key-type key)))))

(ert-deftest jabber-test-omemo-trust-strip-key-type-no-prefix ()
  "Leave key unchanged when no 0x05 prefix."
  (let ((key (unibyte-string #xAB #xCD)))
    (should (equal key (jabber-omemo-trust--strip-key-type key)))))

;;; Group 4: entries function

(ert-deftest jabber-test-omemo-trust-entries-shape ()
  "Entries returns list of (ID VECTOR) from trust records."
  (cl-letf (((symbol-function 'jabber-omemo-store-all-trust)
             (lambda (_acct _jid)
               (list (list :device-id 12345
                           :identity-key (unibyte-string #x05 #xAB #xCD)
                           :trust 1
                           :first-seen 1710000000)
                     (list :device-id 67890
                           :identity-key (unibyte-string #x05 #xEF #x01)
                           :trust 2
                           :first-seen nil)))))
    (let ((jabber-omemo-trust--account "alice@example.com")
          (jabber-omemo-trust--peer "bob@example.com"))
      (let ((entries (jabber-omemo-trust--entries)))
        (should (= 2 (length entries)))
        ;; First entry: 05 stripped, fingerprint is just AB CD
        (let ((entry (car entries)))
          (should (= 12345 (car entry)))
          (should (vectorp (cadr entry)))
          (should (string= "12345" (aref (cadr entry) 0)))
          (should (string= "TOFU" (aref (cadr entry) 1)))
          (should (string= "AB CD" (aref (cadr entry) 2)))
          (should (not (string= "" (aref (cadr entry) 3)))))
        ;; Second entry
        (let ((entry (cadr entries)))
          (should (= 67890 (car entry)))
          (should (string= "verified" (aref (cadr entry) 1)))
          (should (string= "" (aref (cadr entry) 3))))))))

(ert-deftest jabber-test-omemo-trust-entries-empty ()
  "Entries returns nil for no trust records."
  (cl-letf (((symbol-function 'jabber-omemo-store-all-trust)
             (lambda (_acct _jid) nil)))
    (let ((jabber-omemo-trust--account "alice@example.com")
          (jabber-omemo-trust--peer "bob@example.com"))
      (should (null (jabber-omemo-trust--entries))))))

;;; Group 5: session reset

(ert-deftest jabber-test-omemo-trust-reset-session-rebuilds-device ()
  "Reset command rebuilds the selected peer device session."
  (let (called callback messages)
    (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point)
               (lambda () 42))
              ((symbol-function 'jabber-connection-active-p)
               (lambda (jc) (eq jc 'live-jc)))
              ((symbol-function 'jabber-find-active-connection)
               (lambda (_jc) 'live-jc))
              ((symbol-function 'jabber-omemo--reset-session)
               (lambda (jc jid did cb)
                 (setq called (list jc jid did)
                       callback cb)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (let ((jabber-omemo-trust--jc 'stale-jc)
            (jabber-omemo-trust--peer "alice@example.com"))
        (jabber-omemo-reset-session)
        (should (equal '(live-jc "alice@example.com" 42) called))
        (funcall callback 'fresh-session)
        (should (equal '("OMEMO: rebuilt session for alice@example.com device 42"
                         "OMEMO: resetting session for alice@example.com device 42")
                       messages))))))

(ert-deftest jabber-test-omemo-trust-reset-session-reports-failure ()
  "Reset command reports a failed asynchronous rebuild."
  (let (callback messages)
    (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point)
               (lambda () 42))
              ((symbol-function 'jabber-connection-active-p)
               (lambda (_jc) t))
              ((symbol-function 'jabber-omemo--reset-session)
               (lambda (_jc _jid _did cb) (setq callback cb)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (let ((jabber-omemo-trust--jc 'fake-jc)
            (jabber-omemo-trust--peer "alice@example.com"))
        (jabber-omemo-reset-session)
        (funcall callback nil)
        (should (equal '("OMEMO: could not rebuild session for alice@example.com device 42"
                         "OMEMO: resetting session for alice@example.com device 42")
                       messages))))))

(ert-deftest jabber-test-omemo-trust-reset-session-requires-active-connection ()
  "Reset refuses to delete state when no active connection exists."
  (let (called)
    (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point)
               (lambda () 42))
              ((symbol-function 'jabber-connection-active-p)
               (lambda (_jc) nil))
              ((symbol-function 'jabber-find-active-connection)
               (lambda (_jc) nil))
              ((symbol-function 'jabber-omemo--reset-session)
               (lambda (&rest _) (setq called t))))
      (let ((jabber-omemo-trust--jc 'stale-jc)
            (jabber-omemo-trust--peer "alice@example.com"))
        (should-error (jabber-omemo-reset-session) :type 'user-error)
        (should-not called)))))

(ert-deftest jabber-test-omemo-trust-delete-invalidates-cache ()
  "Deleting a peer device must retire its live session without rebuilding."
  (let ((jabber-omemo--sessions (make-hash-table :test 'equal))
        (jabber-omemo-trust--account "me@example.com")
        (jabber-omemo-trust--peer "peer@example.com")
        (jabber-omemo-trust--jc 'fake-jc))
    (puthash (jabber-omemo--session-key "me@example.com" "peer@example.com" 7)
             'old-session jabber-omemo--sessions)
    (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point) (lambda () 7))
              ((symbol-function 'jabber-connection-bare-jid)
               (lambda (_) "me@example.com"))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'tabulated-list-print) #'ignore)
              ((symbol-function 'jabber-omemo-store-delete-trust) #'ignore)
              ((symbol-function 'jabber-omemo-store-delete-session) #'ignore)
              ((symbol-function 'jabber-omemo-store-load-session) #'ignore))
      (jabber-omemo-trust-delete)
      (should-not (jabber-omemo--get-session 'fake-jc "peer@example.com" 7)))))

(ert-deftest jabber-test-omemo-trust-set-untrusted-invalidates-cache ()
  "Untrusting a device evicts its cached session while preserving untrusted status."
  (let* ((dir (make-temp-file "jabber-untrust-test-" t))
         (jabber-db-path (expand-file-name "test.sqlite" dir))
         (jabber-db--connection nil)
         (jabber-omemo--sessions (make-hash-table :test 'equal))
         (jabber-omemo-trust--account "me@example.com")
         (jabber-omemo-trust--peer "peer@example.com")
         (jabber-omemo-trust--jc 'fake-jc)
         (key (jabber-omemo--session-key "me@example.com" "peer@example.com" 7)))
    (unwind-protect
        (progn
          (jabber-db-ensure-open)
          (jabber-omemo-store-save-trust "me@example.com" "peer@example.com" 7 "id" 2)
          (jabber-omemo-store-save-session "me@example.com" "peer@example.com" 7 "sess")
          (puthash key 'live-session jabber-omemo--sessions)
          (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point)
                     (lambda () 7))
                    ((symbol-function 'tabulated-list-print) #'ignore))
            (jabber-omemo-trust-set-untrusted))
          (should-not (gethash key jabber-omemo--sessions))
          (should-not (jabber-omemo-store-load-session
                       "me@example.com" "peer@example.com" 7))
          (should (= -1 (plist-get (jabber-omemo-store-load-trust
                                    "me@example.com" "peer@example.com" 7)
                                   :trust))))
      (jabber-db-close)
      (delete-directory dir t))))

(ert-deftest jabber-test-omemo-trust-delete-prunes-fetched-peer ()
  "Deleting a peer device removes it from the fetched display list."
  (let ((jabber-omemo--sessions (make-hash-table :test 'equal))
        (jabber-omemo-trust--account "me@example.com")
        (jabber-omemo-trust--peer "peer@example.com")
        (jabber-omemo-trust--jc 'fake-jc)
        (jabber-omemo-trust--fetched '((7 . "k7") (8 . "k8"))))
    (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point) (lambda () 7))
              ((symbol-function 'jabber-connection-bare-jid)
               (lambda (_) "me@example.com"))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'tabulated-list-print) #'ignore)
              ((symbol-function 'jabber-omemo--delete-session) #'ignore))
      (jabber-omemo-trust-delete)
      (should (equal '((8 . "k8")) jabber-omemo-trust--fetched)))))

(ert-deftest jabber-test-omemo-trust-refresh-callback-ignores-deleted-device ()
  "In-flight list or bundle replies ignore devices deleted since fetch start."
  (dolist (mode '(show refresh cross-view cross-view-pre-list))
    (let (list-cb bundle-cb ensured bundle-fetched buf other-buf)
      (unwind-protect
          (let ((jabber-omemo--available t)
                (jabber-omemo--device-lists (make-hash-table :test 'equal))
                (jabber-omemo--sessions (make-hash-table :test 'equal))
                (jabber-omemo-trust--delete-seq 0)
                (jabber-omemo-trust--device-deletes
                 (make-hash-table :test 'equal)))
            (cl-letf (((symbol-function 'tabulated-list-print) #'ignore)
                      ((symbol-function 'switch-to-buffer)
                       (lambda (b) (setq buf b)))
                      ((symbol-function 'jabber-connection-bare-jid)
                       (lambda (_) "me@example.com"))
                      ((symbol-function 'jabber-omemo--get-device-id)
                       (lambda (_) 99))
                      ((symbol-function 'jabber-omemo--remove-device) #'ignore)
                      ((symbol-function 'jabber-omemo--fetch-device-list)
                       (lambda (_jc _peer cb)
                         (if (eq mode 'cross-view-pre-list)
                             (setq list-cb cb)
                           (funcall cb '(7)))))
                      ((symbol-function 'jabber-omemo--fetch-bundle)
                       (lambda (_jc _peer _did cb)
                         (setq bundle-fetched t
                               bundle-cb cb)))
                      ((symbol-function 'jabber-omemo-trust--device-at-point) (lambda () 7))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                      ((symbol-function 'jabber-omemo--delete-session) #'ignore)
                      ((symbol-function 'jabber-omemo-store-ensure-trust)
                       (lambda (&rest _) (setq ensured t))))
              (pcase mode
                ('show
                 (jabber-omemo-show-trust 'fake-jc "peer@example.com")
                 (with-current-buffer buf
                   (jabber-omemo-trust-delete)))
                ('refresh
                 (setq buf (generate-new-buffer " *omemo-trust-test*"))
                 (with-current-buffer buf
                   (jabber-omemo-trust-mode)
                   (setq-local jabber-omemo-trust--account "me@example.com"
                               jabber-omemo-trust--peer "peer@example.com"
                               jabber-omemo-trust--jc 'fake-jc)
                   (jabber-omemo-trust-refresh)
                   (jabber-omemo-trust-delete)))
                ('cross-view
                 (jabber-omemo-show-trust 'fake-jc "me@example.com")
                 (let ((trust-cb bundle-cb)
                       (trust-buf buf))
                   (jabber-omemo-show-fingerprints 'fake-jc)
                   (setq other-buf buf
                         buf trust-buf
                         bundle-cb trust-cb)
                   (with-current-buffer other-buf
                     (jabber-omemo-trust-delete))))
                ('cross-view-pre-list
                 (jabber-omemo-show-trust 'fake-jc "me@example.com")
                 (let ((trust-list-cb list-cb)
                       (trust-buf buf))
                   (jabber-omemo-show-fingerprints 'fake-jc)
                   (setq other-buf buf
                         buf trust-buf)
                   (with-current-buffer other-buf
                     (jabber-omemo-trust-delete))
                   ;; Pre-deletion device-list reply must not fetch bundle for deleted device 7.
                   (funcall trust-list-cb '(7))
                   (should-not bundle-fetched))))
              (when bundle-cb
                (with-current-buffer buf
                  (funcall bundle-cb '(:identity-key "ik7"))))
              (with-current-buffer buf
                (should-not ensured)
                (should-not jabber-omemo-trust--fetched))))
        (when (buffer-live-p buf)
          (kill-buffer buf))
        (when (buffer-live-p other-buf)
          (kill-buffer other-buf))))))

(ert-deftest jabber-test-omemo-trust-delete-durable-state-and-rollback ()
  "Peer and own-device deletion are atomic across SQLite and the cache."
  (dolist (own '(nil t))
    (dolist (fail-table '(nil "omemo_sessions" "omemo_skipped_keys" "omemo_trust"))
      (let* ((dir (make-temp-file "jabber-delete-test-" t))
             (jabber-db-path (expand-file-name "test.sqlite" dir))
             (jabber-db--connection nil)
             (jabber-omemo--sessions (make-hash-table :test 'equal))
             (jabber-omemo-trust--account "me@example.com")
             (jabber-omemo-trust--peer
              (if own "me@example.com" "peer@example.com"))
             (jabber-omemo-trust--jc 'fake-jc)
             (key (jabber-omemo--session-key
                   jabber-omemo-trust--account jabber-omemo-trust--peer 7))
             removed rebuilt)
        (unwind-protect
            (progn
              (jabber-db-ensure-open)
              (jabber-omemo-store-save-session
               jabber-omemo-trust--account jabber-omemo-trust--peer 7 "session")
              (jabber-omemo-store-save-trust
               jabber-omemo-trust--account jabber-omemo-trust--peer 7 "identity" 2)
              (sqlite-execute
               jabber-db--connection
               "INSERT INTO omemo_skipped_keys
                (account, jid, device_id, dh_key, message_number, message_key, created_at)
                VALUES (?, ?, 7, 'dh', 1, 'key', 0)"
               (list jabber-omemo-trust--account jabber-omemo-trust--peer))
              (puthash key 'old-session jabber-omemo--sessions)
              (puthash "unrelated" 'other-session jabber-omemo--sessions)
              (when fail-table
                (sqlite-execute
                 jabber-db--connection
                 (format "CREATE TEMP TRIGGER fail_delete BEFORE DELETE ON %s
                          BEGIN SELECT RAISE(ABORT, 'injected failure'); END"
                         fail-table)))
              (cl-letf (((symbol-function 'jabber-omemo-trust--device-at-point)
                         (lambda () 7))
                        ((symbol-function 'jabber-omemo--get-device-id)
                         (lambda (_) 99))
                        ((symbol-function 'jabber-connection-bare-jid)
                         (lambda (_) jabber-omemo-trust--account))
                        ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                        ((symbol-function 'tabulated-list-print) #'ignore)
                        ((symbol-function 'jabber-omemo--ensure-sessions)
                         (lambda (&rest _) (setq rebuilt t)))
                        ((symbol-function 'jabber-omemo--remove-device)
                         (lambda (&rest _) (setq removed t))))
                (if fail-table
                    (should-error (jabber-omemo-trust-delete))
                  (jabber-omemo-trust-delete))
                (should-not rebuilt)
                (should (eq (and own (not fail-table)) removed))
                (should (eq (gethash key jabber-omemo--sessions)
                            (and fail-table 'old-session)))
                (unless fail-table
                  (should-not (jabber-omemo--get-session
                               'fake-jc jabber-omemo-trust--peer 7))))
              (should (eq 'other-session (gethash "unrelated" jabber-omemo--sessions)))
              ;; Reopen the real database; TEMP failure triggers are gone.
              (jabber-db-close)
              (dolist (table '("omemo_sessions" "omemo_skipped_keys" "omemo_trust"))
                (should (= (caar (sqlite-select
                                 (jabber-db-ensure-open)
                                 (format "SELECT COUNT(*) FROM %s" table)))
                           (if fail-table 1 0)))))
          (jabber-db-close)
          (delete-directory dir t))))))

(provide 'jabber-test-omemo-trust)
;;; jabber-test-omemo-trust.el ends here
