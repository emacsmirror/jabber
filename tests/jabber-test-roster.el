;;; jabber-test-roster.el --- Tests for jabber-roster  -*- lexical-binding: t; -*-

;;; Commentary:

;; Roster display.

;;; Code:

(require 'ert)

;; Pre-define variables that jabber-muc.el expects at load time:
(defvar jabber-body-printers nil)
(defvar jabber-message-chain nil)
(defvar jabber-presence-chain nil)
(defvar jabber-iq-chain nil)
(defvar jabber-jid-obarray (make-vector 127 0))

(require 'jabber-roster)

;;; Group 1: jabber-fix-status

(ert-deftest jabber-test-roster-fix-status-trailing-newlines ()
  "Trailing newlines are removed."
  (let ((jabber-remove-newlines nil))
    (should (string= (jabber-fix-status "Hello\n\n") "Hello"))))

(ert-deftest jabber-test-roster-fix-status-internal-newlines-removed ()
  "Internal newlines removed when jabber-remove-newlines is t."
  (let ((jabber-remove-newlines t))
    (should (string= (jabber-fix-status "line1\nline2") "line1 line2"))))

(ert-deftest jabber-test-roster-fix-status-internal-newlines-kept ()
  "Internal newlines kept when jabber-remove-newlines is nil."
  (let ((jabber-remove-newlines nil))
    (should (string= (jabber-fix-status "line1\nline2") "line1\nline2"))))

(ert-deftest jabber-test-roster-fix-status-nil ()
  "Nil input returns nil."
  (should (null (jabber-fix-status nil))))

(provide 'jabber-test-roster)
;;; jabber-test-roster.el ends here
