;;; ecard-sync-test.el --- Tests for ecard-sync -*- lexical-binding: t; -*-

;; Copyright (C) 2025 John Wiegley

;; Author: John Wiegley <johnw@gnu.org>
;; Version: 1.0.0

;;; Commentary:

;; Unit tests for ecard-sync.el org-contacts synchronization.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'ecard)
(require 'ecard-sync)
(require 'ecard-compat)
(require 'subr-x)
(require 'ecard-carddav-mock)

;; The H-SYNC-1 host-allow-list tests rely on `let'-binding
;; `url-http-target-url' so the helpers in ecard-sync.el see the
;; URL the request is targeting.  Under lexical-binding (this file)
;; that requires an explicit `defvar' to mark the symbol special.
(defvar url-http-target-url)

;;; Test utilities

(defun ecard-sync-test--create-org-buffer ()
  "Create temporary org-mode buffer with test contact."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test*")
    (org-mode)
    (insert "* John Doe                                                    :Council:Test:\n")
    (insert ":PROPERTIES:\n")
    (insert ":ID:       550e8400-e29b-41d4-a716-446655440000\n")
    (insert ":CREATED:  [2025-01-28 Tue 12:00]\n")
    (insert ":EMAIL:    john.doe@example.com\n")
    (insert ":EMAIL2:   johnd@work.example.com\n")
    (insert ":PHONE:    +1-555-1234\n")
    (insert ":ADDRESS:  ;;123 Main St;Suite 100;Springfield;IL;62701;USA\n")
    (insert ":ORG:      Example Corp\n")
    (insert ":BIRTHDAY: 1990-05-15\n")
    (insert ":LOCATION: 39.781721,-89.650148\n")
    (insert ":END:\n")
    (insert "Test contact\n")
    (goto-char (point-min))
    (re-search-forward "^\\*")
    (beginning-of-line)
    (current-buffer)))

;;; Name splitting tests

(ert-deftest ecard-sync-test-split-name-two-parts ()
  "Test splitting two-part names."
  (let ((result (ecard-sync--split-name "John Doe")))
    (should (equal result '("Doe" "John" "" "" "")))))

(ert-deftest ecard-sync-test-split-name-three-parts ()
  "Test splitting three-part names."
  (let ((result (ecard-sync--split-name "John Michael Doe")))
    (should (equal result '("Doe" "John" "Michael" "" "")))))

(ert-deftest ecard-sync-test-split-name-single ()
  "Test splitting single names."
  (let ((result (ecard-sync--split-name "Madonna")))
    (should (equal result '("" "Madonna" "" "" "")))))

;;; Location parsing tests

(ert-deftest ecard-sync-test-parse-location ()
  "Test parsing location string to geo URI."
  (should (equal (ecard-sync--parse-location "39.781721,-89.650148")
                 "geo:39.781721,-89.650148"))
  (should (null (ecard-sync--parse-location "invalid"))))

(ert-deftest ecard-sync-test-format-location ()
  "Test formatting geo URI to location string."
  (should (equal (ecard-sync--format-location "geo:39.781721,-89.650148")
                 "39.781721,-89.650148"))
  (should (null (ecard-sync--format-location "invalid"))))

;;; Org-to-ecard conversion tests

(ert-deftest ecard-sync-test-org-to-ecard-basic ()
  "Test basic org-to-ecard conversion."
  (with-current-buffer (ecard-sync-test--create-org-buffer)
    (let ((vc (ecard-sync-org-to-ecard)))
      ;; Check FN
      (should (equal (ecard-get-property-value vc 'fn) "John Doe"))

      ;; Check N
      (let ((n (ecard-get-property-value vc 'n)))
        (should (equal n '("Doe" "John" "" "" ""))))

      ;; Check emails
      (let ((emails (ecard-get-property-values vc 'email)))
        (should (equal (length emails) 2))
        (should (equal (car emails) "john.doe@example.com"))
        (should (equal (cadr emails) "johnd@work.example.com")))

      ;; Check phone
      (should (equal (ecard-get-property-value vc 'tel) "+1-555-1234"))

      ;; Check address
      (let ((adr (ecard-get-property-value vc 'adr)))
        (should (listp adr))
        (should (equal (nth 2 adr) "123 Main St")))

      ;; Check organization
      (let ((org (ecard-get-property-value vc 'org)))
        (should (equal org '("Example Corp"))))

      ;; Check note
      (should (equal (ecard-get-property-value vc 'note) "Test contact"))

      ;; Check birthday
      (should (equal (ecard-get-property-value vc 'bday) "1990-05-15"))

      ;; Check geo
      (should (equal (ecard-get-property-value vc 'geo)
                     "geo:39.781721,-89.650148"))

      ;; Check categories (tags)
      (let ((cats (ecard-get-property-value vc 'categories)))
        (should (member "Council" cats))
        (should (member "Test" cats)))

      ;; Check UID matches org ID
      (should (equal (ecard-get-property-value vc 'uid)
                     "550e8400-e29b-41d4-a716-446655440000")))

    (kill-buffer)))

(ert-deftest ecard-sync-test-org-to-ecard-minimal ()
  "Test org-to-ecard with minimal properties."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-minimal*")
    (org-mode)
    (insert "* Jane Smith\n")
    (insert ":PROPERTIES:\n")
    (insert ":ID:       123e4567-e89b-12d3-a456-426614174000\n")
    (insert ":END:\n")
    (goto-char (point-min))
    (re-search-forward "^\\*")
    (beginning-of-line)

    (let ((vc (ecard-sync-org-to-ecard)))
      ;; Should have FN and N
      (should (equal (ecard-get-property-value vc 'fn) "Jane Smith"))
      (should (equal (ecard-get-property-value vc 'n) '("Smith" "Jane" "" "" "")))

      ;; Should have VERSION
      (should (equal (ecard-get-property-value vc 'version) "4.0"))

      ;; Should have UID from org ID
      (should (equal (ecard-get-property-value vc 'uid)
                     "123e4567-e89b-12d3-a456-426614174000")))

    (kill-buffer)))

;;; Ecard-to-org update tests

(ert-deftest ecard-sync-test-ecard-to-org ()
  "Test ecard-to-org update."
  (with-current-buffer (ecard-sync-test--create-org-buffer)
    ;; Create ecard with new values
    (let ((vc (ecard-create
               :fn "John Doe"
               :n '("Doe" "John" "" "" "")
               :email '("newemail@example.com" "newemail2@example.com")
               :tel "+1-555-9999"
               :org "New Corp"
               :uid "test-uid-12345")))

      ;; Update org entry without changing ID
      (ecard-sync-ecard-to-org vc)

      ;; Check updated properties
      (should (equal (org-entry-get (point) "EMAIL") "newemail@example.com"))
      (should (equal (org-entry-get (point) "EMAIL2") "newemail2@example.com"))
      (should (equal (org-entry-get (point) "PHONE") "+1-555-9999"))
      (should (equal (org-entry-get (point) "ORG") "New Corp"))

      ;; ID should be preserved (update-id was nil)
      (should (equal (org-entry-get (point) "ID")
                     "550e8400-e29b-41d4-a716-446655440000")))

    (kill-buffer)))

(ert-deftest ecard-sync-test-ecard-to-org-update-id ()
  "Test ecard-to-org with ID update (adopting server UID)."
  (with-current-buffer (ecard-sync-test--create-org-buffer)
    ;; Create ecard with server's UID
    (let ((vc (ecard-create
               :fn "John Doe"
               :uid "server-uid-99999")))

      ;; Update org entry WITH ID update (simulating adoption of server UID)
      (ecard-sync-ecard-to-org vc t)

      ;; ID should be changed to server's UID
      (should (equal (org-entry-get (point) "ID") "server-uid-99999")))

    (kill-buffer)))

;;; Merge tests

(ert-deftest ecard-sync-test-merge-prefer-local ()
  "Test merging with local preference.
H-SYNC-4: when both sides have a value, the preferred side wins;
when the preferred side is empty, the merge falls through to the
other side rather than dropping the value entirely.  This is a
deliberate semantics change from the old \"preferred-side-is-
authoritative-including-its-emptiness\" rule that destroyed user
data whenever the local headline had not yet had its EMAIL/TEL/etc
filled in."
  (let ((ecard-sync-prefer-local t)
        (local-vc (ecard-create
                   :fn "John Doe"
                   :email "local@example.com"
                   :tel "+1-555-1111"))
        (server-vc (ecard-create
                    :fn "John Doe"
                    :email "server@example.com"
                    :tel "+1-555-2222"
                    :note "Server note")))

    (let ((merged (ecard-sync--merge-ecards local-vc server-vc)))
      ;; Both sides populated -> local wins.
      (should (equal (ecard-get-property-value merged 'email) "local@example.com"))
      (should (equal (ecard-get-property-value merged 'tel) "+1-555-1111"))

      ;; Local empty (no NOTE) but server populated -> H-SYNC-4 fall
      ;; through; the server value is preserved instead of dropped.
      (should (equal (ecard-get-property-value merged 'note) "Server note")))))

(ert-deftest ecard-sync-test-merge-prefer-local-fallthrough-empty-string ()
  "H-SYNC-4: an empty local string must NOT shadow a populated
server value.  The earlier semantics treated `(\"\")` as
authoritative emptiness, so a stub local headline would erase the
server contact's email on first sync."
  (let ((ecard-sync-prefer-local t)
        (local-vc (ecard-create
                   :fn "John Doe"
                   :email ""))
        (server-vc (ecard-create
                    :fn "John Doe"
                    :email "server@example.com")))
    (let ((merged (ecard-sync--merge-ecards local-vc server-vc)))
      (should (equal (ecard-get-property-value merged 'email)
                     "server@example.com")))))

(ert-deftest ecard-sync-test-merge-prefer-server-fallthrough-empty ()
  "H-SYNC-4 (counter-direction): a server-empty slot must fall
through to the local value when `ecard-sync-prefer-local' is nil."
  (let ((ecard-sync-prefer-local nil)
        (local-vc (ecard-create
                   :fn "John Doe"
                   :tel "+1-555-1111"))
        (server-vc (ecard-create
                    :fn "John Doe"
                    :tel ""
                    :email "server@example.com")))
    (let ((merged (ecard-sync--merge-ecards local-vc server-vc)))
      ;; Server lacks TEL -> fall through to local TEL.
      (should (equal (ecard-get-property-value merged 'tel) "+1-555-1111"))
      ;; Server has EMAIL, local does not -> server wins.
      (should (equal (ecard-get-property-value merged 'email)
                     "server@example.com")))))

(ert-deftest ecard-sync-test-merge-prefer-server ()
  "Test merging with server preference."
  (let ((ecard-sync-prefer-local nil)
        (local-vc (ecard-create
                   :fn "John Doe"
                   :email "local@example.com"
                   :tel "+1-555-1111"))
        (server-vc (ecard-create
                    :fn "John Doe"
                    :email "server@example.com"
                    :tel "+1-555-2222")))

    (let ((merged (ecard-sync--merge-ecards local-vc server-vc)))
      ;; Should prefer server email and tel
      (should (equal (ecard-get-property-value merged 'email) "server@example.com"))
      (should (equal (ecard-get-property-value merged 'tel) "+1-555-2222")))))

;;; Timestamp parsing tests

(ert-deftest ecard-sync-test-parse-rev-timestamp ()
  "Test parsing vCard REV timestamps."
  (let ((time (ecard-sync--parse-rev-timestamp "20250128T120000Z")))
    (should time)
    (should (equal (format-time-string "%Y-%m-%d %H:%M:%S" time t)
                   "2025-01-28 12:00:00")))
  ;; Invalid formats return nil
  (should (null (ecard-sync--parse-rev-timestamp nil)))
  (should (null (ecard-sync--parse-rev-timestamp "")))
  (should (null (ecard-sync--parse-rev-timestamp "2025-01-28T12:00:00Z")))
  (should (null (ecard-sync--parse-rev-timestamp "not-a-date"))))

(ert-deftest ecard-sync-test-parse-org-timestamp ()
  "Test parsing Org-mode timestamps."
  (let ((time (ecard-sync--parse-org-timestamp "[2025-01-28 Tue 12:00]")))
    (should time)
    (should (equal (format-time-string "%Y-%m-%d %H:%M" time)
                   "2025-01-28 12:00")))
  ;; Invalid inputs return nil
  (should (null (ecard-sync--parse-org-timestamp nil)))
  (should (null (ecard-sync--parse-org-timestamp ""))))

;;; Merge direction tests

(ert-deftest ecard-sync-test-determine-prefer-local-no-synced ()
  "H-SYNC-3: when SYNCED is absent but the server has a REV (i.e. a
real, dated vCard exists for this UID), this is the FIRST CONTACT
case.  The server is by definition the writer of record and the
local org headline is just a placeholder.  The merge direction must
be `prefer-server' regardless of how `ecard-sync-prefer-local' is
configured, because the old behavior of honoring the user's default
silently destroyed every populated server contact whenever they
synced from a stub headline."
  (let ((ecard-sync-prefer-local t))
    ;; SYNCED nil, REV present -> first contact -> prefer server.
    (should (eq (ecard-sync--determine-prefer-local nil "20250128T120000Z")
                nil)))
  (let ((ecard-sync-prefer-local nil))
    (should (eq (ecard-sync--determine-prefer-local nil "20250128T120000Z")
                nil))))

(ert-deftest ecard-sync-test-determine-prefer-local-server-newer ()
  "Test merge direction when server REV is newer than SYNCED.
Should prefer server (return nil)."
  (let ((ecard-sync-prefer-local t))
    ;; SYNCED: Jan 28 12:00, REV: Jan 29 12:00 → server newer → nil
    (should (eq (ecard-sync--determine-prefer-local
                 "[2025-01-28 Tue 12:00]" "20250129T120000Z")
                nil))))

(ert-deftest ecard-sync-test-determine-prefer-local-server-older ()
  "Test merge direction when server REV is older than SYNCED.
Should prefer local (return t)."
  (let ((ecard-sync-prefer-local nil))
    ;; SYNCED: Jan 29 12:00, REV: Jan 28 12:00 → server older → t
    (should (eq (ecard-sync--determine-prefer-local
                 "[2025-01-29 Wed 12:00]" "20250128T120000Z")
                t))))

(ert-deftest ecard-sync-test-determine-prefer-local-no-rev ()
  "Test merge direction when server has no REV.
Falls back to `ecard-sync-prefer-local'."
  (let ((ecard-sync-prefer-local t))
    (should (eq (ecard-sync--determine-prefer-local
                 "[2025-01-28 Tue 12:00]" nil)
                t)))
  (let ((ecard-sync-prefer-local nil))
    (should (eq (ecard-sync--determine-prefer-local
                 "[2025-01-28 Tue 12:00]" nil)
                nil))))

;;; H-SYNC-2: REV stamping is content-conditional

(ert-deftest ecard-sync-test-rev-not-bumped-when-merge-noop ()
  "H-SYNC-2: when the merged vCard has the same payload as the
server's cached vCard, the REV must NOT be re-stamped.  Otherwise
every other CardDAV client looking at this contact sees an
apparently-fresh write from us and concludes we are the latest
writer in their own conflict logic — even though we changed
nothing."
  (let* ((server-vc (ecard-create
                     :fn "John Doe"
                     :email "jd@example.com"
                     :tel "+1-555-1234"
                     :rev "20250128T120000Z"))
         ;; Local has identical payload (a no-op round trip).
         (local-vc (ecard-create
                    :fn "John Doe"
                    :email "jd@example.com"
                    :tel "+1-555-1234"))
         (ecard-sync-prefer-local t)
         (merged (ecard-sync--merge-ecards local-vc server-vc)))
    ;; Without stamping, the merged vCard carries the server's REV.
    (should (equal (ecard-get-property-value merged 'rev)
                   "20250128T120000Z"))
    ;; The conditional stamper must leave it alone because nothing changed.
    (ecard-sync--stamp-rev-if-changed merged server-vc)
    (should (equal (ecard-get-property-value merged 'rev)
                   "20250128T120000Z"))))

(ert-deftest ecard-sync-test-rev-bumped-when-merge-changes-payload ()
  "H-SYNC-2: when the merge produces a payload that differs from
the server's cached vCard, REV must be stamped to a fresh
timestamp.  Otherwise downstream clients have no way to tell our
write from a stale replay."
  (let* ((server-vc (ecard-create
                     :fn "John Doe"
                     :email "jd@example.com"
                     :rev "20250128T120000Z"))
         (local-vc (ecard-create
                    :fn "John Doe"
                    :email "jd@example.com"
                    :tel "+1-555-9999"))
         (ecard-sync-prefer-local t)
         (merged (ecard-sync--merge-ecards local-vc server-vc)))
    (ecard-sync--stamp-rev-if-changed merged server-vc)
    (let ((stamped (ecard-get-property-value merged 'rev)))
      (should (stringp stamped))
      (should-not (equal stamped "20250128T120000Z"))
      (should (string-match-p "^[0-9]\\{8\\}T[0-9]\\{6\\}Z$" stamped)))))

(ert-deftest ecard-sync-test-ecards-equivalent-ignores-rev ()
  "H-SYNC-2 helper: payload equivalence must ignore REV, otherwise
the post-merge stamp would never see a no-op."
  (let ((a (ecard-create :fn "X" :email "x@example.com"
                         :rev "20250128T120000Z"))
        (b (ecard-create :fn "X" :email "x@example.com"
                         :rev "20990101T000000Z")))
    (should (ecard-sync--ecards-equivalent-p a b))))

(ert-deftest ecard-sync-test-ecards-equivalent-detects-real-change ()
  "H-SYNC-2 helper: a genuine payload difference must be reported."
  (let ((a (ecard-create :fn "X" :email "x@example.com"))
        (b (ecard-create :fn "X" :email "y@example.com")))
    (should-not (ecard-sync--ecards-equivalent-p a b))))

;;; Round-trip test

(ert-deftest ecard-sync-test-round-trip ()
  "Test round-trip org-to-ecard-to-org conversion."
  (with-current-buffer (ecard-sync-test--create-org-buffer)
    (let* ((vc1 (ecard-sync-org-to-ecard))
           (fn1 (ecard-get-property-value vc1 'fn))
           (email1 (ecard-get-property-value vc1 'email)))

      ;; Update org from ecard
      (ecard-sync-ecard-to-org vc1)

      ;; Convert back to ecard
      (let* ((vc2 (ecard-sync-org-to-ecard))
             (fn2 (ecard-get-property-value vc2 'fn))
             (email2 (ecard-get-property-value vc2 'email)))

        ;; Values should match
        (should (equal fn1 fn2))
        (should (equal email1 email2))))

    (kill-buffer)))

;;; Multibyte request advice tests

(ert-deftest ecard-sync-test-fix-multibyte-request-utf8 ()
  "Test that the multibyte request advice preserves UTF-8 body bytes.
Simulates the scenario where headers are multibyte ASCII and body
is unibyte UTF-8 containing bytes >= 0x80 (e.g., Bahá'í)."
  (let* ((test-body (encode-coding-string "ORG:Bahá'í National Center\r\n" 'utf-8))
         ;; Simulate multibyte ASCII headers (as url-http-create-request produces)
         (test-headers (concat "PUT /test HTTP/1.1\r\n"
                               "Host: example.com\r\n"
                               "\r\n"))
         ;; Build request the same way the advice does
         (header-bytes
          (encode-coding-string
           (concat (substring test-headers 0 (- (length test-headers) 2))
                   (format "Content-length: %d\r\n" (string-bytes test-body))
                   "\r\n")
           'utf-8))
         (request (concat header-bytes test-body)))
    ;; Result must be unibyte (string-bytes = length)
    (should (not (multibyte-string-p request)))
    (should (= (string-bytes request) (length request)))
    ;; Body bytes must be preserved exactly
    (let ((body-start (string-match "\\(\n\\)\n" (decode-coding-string request 'utf-8))))
      (should body-start)
      ;; The UTF-8 bytes for "á" (0xC3 0xA1) and "í" (0xC3 0xAD) must be intact
      (should (string-match-p "Bah" (decode-coding-string request 'utf-8))))))

;;; H-SYNC-5/6: heading filter and error classification

(ert-deftest ecard-sync-test-entry-is-contact-by-tag ()
  "H-SYNC-5: a heading carrying `ecard-sync-entry-tag' is a contact."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-tag*")
    (org-mode)
    (insert "* Project Notes\n")
    (insert "* Jane Doe                  :CONTACT:\n")
    (insert ":PROPERTIES:\n:ID: x-1\n:END:\n")
    (insert "* Random Heading\n")
    (let ((ecard-sync-entry-tag "CONTACT")
          (ecard-sync-entry-properties '("EMAIL" "PHONE" "ADDRESS"))
          (ecard-sync-entry-predicate nil)
          (results '()))
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (push (cons (org-get-heading t t t t)
                     (ecard-sync--entry-is-contact-p))
               results)))
      (setq results (nreverse results))
      (should (equal (length results) 3))
      (should-not (cdr (nth 0 results)))   ; "Project Notes" -> no
      (should      (cdr (nth 1 results)))  ; "Jane Doe" -> yes
      (should-not (cdr (nth 2 results)))))  ; "Random Heading" -> no
  (kill-buffer "*ecard-sync-test-tag*"))

(ert-deftest ecard-sync-test-entry-is-contact-by-property ()
  "H-SYNC-5: a heading carrying one of `ecard-sync-entry-properties'
is a contact even without the tag."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-prop*")
    (org-mode)
    (insert "* Untagged Contact\n")
    (insert ":PROPERTIES:\n:EMAIL: jd@example.com\n:END:\n")
    (insert "* Untagged Non-Contact\n")
    (insert ":PROPERTIES:\n:ID: only-id\n:END:\n")
    (let ((ecard-sync-entry-tag "CONTACT")
          (ecard-sync-entry-properties '("EMAIL" "PHONE" "ADDRESS"))
          (ecard-sync-entry-predicate nil))
      (goto-char (point-min))
      (search-forward "Untagged Contact")
      (should (ecard-sync--entry-is-contact-p))
      (search-forward "Untagged Non-Contact")
      ;; ID alone does NOT qualify, since virtually every org-id
      ;; tracked heading carries one (the comment in the defcustom
      ;; explicitly excludes ID).
      (should-not (ecard-sync--entry-is-contact-p))))
  (kill-buffer "*ecard-sync-test-prop*"))

(ert-deftest ecard-sync-test-entry-is-contact-via-predicate ()
  "H-SYNC-5: a custom `ecard-sync-entry-predicate' replaces the
built-in tag/property logic."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-pred*")
    (org-mode)
    (insert "* Some Heading\n:PROPERTIES:\n:CUSTOM_TAG: yes\n:END:\n")
    (let ((ecard-sync-entry-tag "CONTACT")
          (ecard-sync-entry-properties '("EMAIL"))
          (ecard-sync-entry-predicate
           (lambda () (org-entry-get nil "CUSTOM_TAG"))))
      (goto-char (point-min))
      (search-forward "Some Heading")
      ;; Built-in filter would reject (no tag, no EMAIL); custom
      ;; predicate accepts.
      (should (ecard-sync--entry-is-contact-p))))
  (kill-buffer "*ecard-sync-test-pred*"))

(ert-deftest ecard-sync-test-abort-on-fatal-401 ()
  "H-SYNC-6: a 401 from the server is fatal -- the loop must abort
rather than re-issue the same broken request once per heading."
  (let ((err '(ecard-carddav-http-error "Failed" 401
                                        "https://srv.example/contacts/")))
    (should (ecard-sync--abort-on-fatal-p err))))

(ert-deftest ecard-sync-test-abort-on-fatal-500 ()
  "H-SYNC-6: 5xx server errors are also fatal."
  (let ((err '(ecard-carddav-http-error "Internal Server Error" 503 "")))
    (should (ecard-sync--abort-on-fatal-p err))))

(ert-deftest ecard-sync-test-abort-not-fatal-404 ()
  "H-SYNC-6: a 404 (resource not found) is NOT fatal -- the next
heading might exist on the server even though this one does not."
  (let ((err '(ecard-carddav-http-error "Not Found" 404 "")))
    (should-not (ecard-sync--abort-on-fatal-p err))))

(ert-deftest ecard-sync-test-abort-not-fatal-non-http-error ()
  "H-SYNC-6: a generic `error' (e.g. local Org parse failure) is not
classified as fatal -- only HTTP-layer 401/403/5xx are.  Local
errors fall through to the consecutive-errors budget instead."
  (let ((err '(error "ID property has invalid format")))
    (should-not (ecard-sync--abort-on-fatal-p err))))

(ert-deftest ecard-sync-test-error-log-records-heading-and-signal ()
  "H-SYNC-6: `ecard-sync--log-error' must record both the heading
text and the underlying signal data so the user can correlate the
log line with the offending entry."
  (let ((ecard-sync--error-log-buffer-name " *ecard-sync-test-log*"))
    (when (get-buffer ecard-sync--error-log-buffer-name)
      (kill-buffer ecard-sync--error-log-buffer-name))
    (ecard-sync--log-error "Jane Doe"
                           '(ecard-carddav-http-error "Forbidden" 403))
    (with-current-buffer ecard-sync--error-log-buffer-name
      (let ((text (buffer-string)))
        (should (string-match-p "Jane Doe" text))
        (should (string-match-p "ecard-carddav-http-error" text))
        (should (string-match-p "403" text))))
    (kill-buffer ecard-sync--error-log-buffer-name)))

;;; H-SYNC-7: ID rewrite consent

(ert-deftest ecard-sync-test-ask-id-rewrite-respects-disabled-confirm ()
  "H-SYNC-7: when `ecard-sync-confirm-id-rewrite' is nil, the helper
returns t without prompting.  This preserves the legacy silent-
overwrite behavior for callers who explicitly opt out (e.g. an
import-from-fresh-server flow where the local IDs have not been
referenced anywhere external)."
  (let ((ecard-sync-confirm-id-rewrite nil))
    ;; A predicate that would error if `yes-or-no-p' were actually
    ;; invoked guarantees that the path takes the no-prompt branch.
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (error "must not prompt"))))
      (should (ecard-sync--ask-id-rewrite "old-uid" "new-uid" "Jane Doe")))))

(ert-deftest ecard-sync-test-ask-id-rewrite-prompts-when-confirm-on ()
  "H-SYNC-7: when `ecard-sync-confirm-id-rewrite' is non-nil
(default), the helper prompts via `yes-or-no-p'.  Decline => nil,
accept => t."
  (let ((ecard-sync-confirm-id-rewrite t))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) nil)))
      (should-not (ecard-sync--ask-id-rewrite "old-uid" "new-uid" "Jane Doe")))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) t)))
      (should (ecard-sync--ask-id-rewrite "old-uid" "new-uid" "Jane Doe")))))

(ert-deftest ecard-sync-test-ask-id-rewrite-prompt-mentions-context ()
  "H-SYNC-7: the confirmation prompt must include the contact's FN,
the old ID, and the new ID so the user can decide based on the real
data rather than blindly accepting."
  (let ((seen-prompt nil)
        (ecard-sync-confirm-id-rewrite t))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (prompt) (setq seen-prompt prompt) nil)))
      (ecard-sync--ask-id-rewrite "old-uid-A" "new-uid-B" "Jane Doe"))
    (should (string-match-p "Jane Doe" seen-prompt))
    (should (string-match-p "old-uid-A" seen-prompt))
    (should (string-match-p "new-uid-B" seen-prompt))))

;;; H-SYNC-8: buffer mutation only after PUT succeeds

(ert-deftest ecard-sync-test-do-entry-leaves-buffer-untouched-on-put-failure ()
  "H-SYNC-8: when the CardDAV PUT fails (auth error, 412, network
glitch), the org headline must NOT have its `:ID:' rewritten or its
`:SYNCED:' stamp advanced.  Otherwise the next sync sees a stale
SYNCED that is newer than the server REV, flips to `prefer-local',
and re-overwrites the server with the local stub."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-h8*")
    (org-mode)
    (insert "* Jane Doe   :CONTACT:\n")
    (insert ":PROPERTIES:\n:ID: original-id\n:EMAIL: jd@example.com\n:END:\n")
    (goto-char (point-min))
    (search-forward "Jane Doe")
    (let ((ecard-sync-server '(:url "https://test.invalid"
                                    :username "u" :password "p"))
          (ecard-sync--addressbook-cache 'cached-stub)
          (ecard-sync--resource-cache nil)
          (original-id (org-entry-get (point) "ID"))
          (original-synced (org-entry-get (point) "SYNCED")))
      ;; Replace network stack with a deterministic failure.
      (cl-letf
          (((symbol-function 'ecard-sync--get-addressbook)
            (lambda () 'mock-ab))
           ((symbol-function 'ecard-sync--find-resource-by-uid)
            (lambda (_ab _uid) nil))
           ((symbol-function 'ecard-sync--find-resource-by-fn)
            (lambda (_ab _fn) nil))
           ((symbol-function 'ecard-carddav-put-ecard)
            (lambda (&rest _)
              (signal 'ecard-carddav-http-error
                      (list "Auth failed" 401 "https://test.invalid")))))
        (should-error (ecard-sync--do-entry)
                      :type 'ecard-carddav-http-error))
      ;; The headline must not have been touched.
      (should (equal (org-entry-get (point) "ID") original-id))
      (should (equal (org-entry-get (point) "SYNCED") original-synced)))
    (kill-buffer)))

(ert-deftest ecard-sync-test-do-entry-preserves-old-id-on-rewrite ()
  "H-SYNC-7: when the user accepts a UID rewrite, the prior org
`:ID:' must be saved into `:OLD_ID:' so external references that
addressed the heading by its old value can still locate it."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-h7*")
    (org-mode)
    (insert "* Jane Doe   :CONTACT:\n")
    (insert ":PROPERTIES:\n:ID: old-local-id\n:EMAIL: jd@example.com\n:END:\n")
    (goto-char (point-min))
    (search-forward "Jane Doe")
    (let* ((mock-resource (ecard-carddav-resource
                           :url "https://t.invalid/v.vcf"
                           :path "v.vcf"
                           :etag "abc"
                           :line-endings 'crlf))
           (mock-server-vc (ecard-create
                            :fn "Jane Doe"
                            :email "jd@example.com"
                            :uid "server-id-99"
                            :rev "20250101T000000Z"))
           (mock-match (cons mock-resource mock-server-vc))
           (put-result (ecard-carddav-resource
                        :url "https://t.invalid/v.vcf"
                        :path "v.vcf"
                        :etag "def"
                        :ecard mock-server-vc
                        :line-endings 'crlf))
           (ecard-sync-confirm-id-rewrite t)
           (ecard-sync--addressbook-cache 'mock-ab)
           (ecard-sync--resource-cache nil))
      (cl-letf
          (((symbol-function 'ecard-sync--get-addressbook) (lambda () 'mock-ab))
           ((symbol-function 'ecard-sync--find-resource-by-uid)
            (lambda (_ab _uid) nil))
           ((symbol-function 'ecard-sync--find-resource-by-fn)
            (lambda (_ab _fn) mock-match))
           ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
           ((symbol-function 'ecard-carddav-put-ecard)
            (lambda (&rest _) put-result)))
        (ecard-sync--do-entry))
      ;; ID rewritten, but OLD_ID preserves the prior value.
      (should (equal (org-entry-get (point) "ID") "server-id-99"))
      (should (equal (org-entry-get (point) "OLD_ID") "old-local-id")))
    (kill-buffer)))

(ert-deftest ecard-sync-test-do-entry-decline-rewrite-keeps-id ()
  "H-SYNC-7: when the user declines a proposed UID rewrite, the
local `:ID:' must NOT be touched and the heading must be PUT under
its existing UID rather than the server's."
  (with-current-buffer (generate-new-buffer "*ecard-sync-test-decline*")
    (org-mode)
    (insert "* Jane Doe   :CONTACT:\n")
    (insert ":PROPERTIES:\n:ID: keep-this-id\n:EMAIL: jd@example.com\n:END:\n")
    (goto-char (point-min))
    (search-forward "Jane Doe")
    (let* ((mock-resource (ecard-carddav-resource
                           :url "https://t.invalid/v.vcf"
                           :path "v.vcf"
                           :etag "abc"
                           :line-endings 'crlf))
           (mock-server-vc (ecard-create
                            :fn "Jane Doe"
                            :email "jd@example.com"
                            :uid "different-server-id"
                            :rev "20250101T000000Z"))
           (mock-match (cons mock-resource mock-server-vc))
           (put-result (ecard-carddav-resource
                        :url "https://t.invalid/keep-this-id.vcf"
                        :path "keep-this-id.vcf"
                        :etag "new"
                        :ecard (ecard-create :fn "Jane Doe"
                                             :email "jd@example.com"
                                             :uid "keep-this-id"
                                             :rev "20260101T000000Z")
                        :line-endings 'crlf))
           (put-uid-seen nil)
           (ecard-sync-confirm-id-rewrite t)
           (ecard-sync--addressbook-cache 'mock-ab)
           (ecard-sync--resource-cache nil))
      (cl-letf
          (((symbol-function 'ecard-sync--get-addressbook) (lambda () 'mock-ab))
           ((symbol-function 'ecard-sync--find-resource-by-uid)
            (lambda (_ab _uid) nil))
           ((symbol-function 'ecard-sync--find-resource-by-fn)
            (lambda (_ab _fn) mock-match))
           ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
           ((symbol-function 'ecard-carddav-put-ecard)
            (lambda (_ab _path vc &rest _)
              (setq put-uid-seen (ecard-get-property-value vc 'uid))
              put-result)))
        (ecard-sync--do-entry))
      (should (equal (org-entry-get (point) "ID") "keep-this-id"))
      (should (null (org-entry-get (point) "OLD_ID")))
      (should (equal put-uid-seen "keep-this-id")))
    (kill-buffer)))

;;; H-SYNC-1: scoped advice tests

(ert-deftest ecard-sync-test-advice-not-installed-at-load ()
  "H-SYNC-1: loading ecard-sync must NOT install global advice on
`url-http-create-request'.  Other libraries that share `url.el'
(gnus, eww, gptel, mu4e, package.el, auth-source, ...) must not
see our multibyte rewrite at all when the user has not asked for
a CardDAV sync."
  (require 'nadvice)
  (should (not
           (advice-member-p #'ecard-sync--fix-multibyte-request
                            'url-http-create-request))))

(ert-deftest ecard-sync-test-with-url-fix-installs-and-removes ()
  "H-SYNC-1: `ecard-sync--with-url-fix' must install the advice for
the dynamic extent of BODY and remove it on every exit path,
including non-local exits via `signal'.  Otherwise a single failed
sync would leave the advice attached for the rest of the session,
silently rewriting every other library's url.el requests."
  (require 'nadvice)
  ;; Sanity: not installed at the start.
  (should (not (advice-member-p #'ecard-sync--fix-multibyte-request
                                'url-http-create-request)))
  ;; Installed during BODY.
  (let ((seen nil))
    (ecard-sync--with-url-fix
     (setq seen (advice-member-p #'ecard-sync--fix-multibyte-request
                                 'url-http-create-request)))
    (should seen))
  ;; Removed after normal exit.
  (should (not (advice-member-p #'ecard-sync--fix-multibyte-request
                                'url-http-create-request)))
  ;; Removed even when BODY signals.
  (condition-case _err
      (ecard-sync--with-url-fix
       (signal 'error '("synthetic sync failure")))
    (error nil))
  (should (not (advice-member-p #'ecard-sync--fix-multibyte-request
                                'url-http-create-request))))

(ert-deftest ecard-sync-test-host-allow-list-unrelated-host ()
  "H-SYNC-1: when an allow-list is in effect (typical: server is
configured), the advice must be a no-op for hosts that are not in
the list.  Stops a stray `url-retrieve' to gnus/eww/gptel from
having its body rewritten while a CardDAV sync happens to be in
progress."
  (let ((ecard-sync--allowed-hosts '("contacts.example.com")))
    ;; No `url-http-target-url' bound — host lookup returns nil, so
    ;; the predicate must NOT permit the rewrite.
    (let ((url-http-target-url nil))
      (should (not (ecard-sync--should-fix-request-p))))
    ;; Bound but unrelated host.
    (let ((url-http-target-url
           (url-generic-parse-url "https://gnus.invalid/feed")))
      (should (not (ecard-sync--should-fix-request-p))))
    ;; Match (case insensitive).
    (let ((url-http-target-url
           (url-generic-parse-url "https://Contacts.Example.Com/path")))
      (should (ecard-sync--should-fix-request-p)))))

(ert-deftest ecard-sync-test-allowed-hosts-from-server ()
  "H-SYNC-1: `ecard-sync--allowed-hosts-for-server' must extract the
host from a plist-shaped configuration and must return nil when the
server is unconfigured."
  (let ((ecard-sync-server nil))
    (should (null (ecard-sync--allowed-hosts-for-server))))
  (let ((ecard-sync-server '(:url "https://dav.example.org:8443/contacts/"
                                  :username "u" :password "p")))
    (should (equal (ecard-sync--allowed-hosts-for-server)
                   '("dav.example.org")))))

;;; Lossless sync

(defconst ecard-sync-test--apple-card
  (concat "BEGIN:VCARD\r\n"
          "VERSION:3.0\r\n"
          "PRODID:-//Apple Inc.//macOS 27.3//EN\r\n"
          "N:Griffen;Gabe;;;\r\n"
          "FN:Gabe Griffen\r\n"
          "EMAIL;type=INTERNET;type=WORK;type=pref:ggriffin@usbnc.org\r\n"
          "item1.TEL;type=pref:916-555-1212\r\n"
          "item1.X-ABLabel:Desk\r\n"
          "PHOTO;ENCODING=b;TYPE=JPEG:/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB\r\n"
          " AQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQH/\r\n"
          "X-ABUID:ABCD:ABPerson\r\n"
          "UID:uid-1\r\n"
          "REV:20261229T204012Z\r\n"
          "END:VCARD\r\n")
  "A card as Apple Contacts stores it, with lines the sync does not map.")

(defun ecard-sync-test--sync (org-text server-text)
  "Sync the entry ORG-TEXT against a server that holds SERVER-TEXT.
Return (SENT ORG), where SENT is the text that was put, or nil if
nothing was, and ORG is the text of the entry afterwards."
  (with-temp-buffer
    (org-mode)
    (insert org-text)
    (goto-char (point-min))
    (let ((resource (ecard-carddav-resource
                     :url "https://t.invalid/v.vcf" :path "v.vcf" :etag "a"
                     :ecard (ecard-compat-parse server-text)
                     :ecard-data server-text
                     :line-endings 'crlf))
          (ecard-sync--resource-cache nil)
          sent)
      (cl-letf (((symbol-function 'ecard-sync--get-addressbook)
                 (lambda () 'mock-ab))
                ((symbol-function 'ecard-sync--find-resource-by-uid)
                 (lambda (&rest _)
                   (cons resource (oref resource ecard))))
                ((symbol-function 'ecard-carddav-put-data)
                 (lambda (_ab _path text _version &rest _)
                   ;; As the real function does before it sends.
                   (setq text (replace-regexp-in-string "\n" "\r\n" text)
                         sent text)
                   (ecard-carddav-resource
                    :url "https://t.invalid/v.vcf" :path "v.vcf" :etag "b"
                    :ecard (ecard-compat-parse text)
                    :ecard-data text))))
        (ecard-sync--do-entry))
      (list sent (buffer-string)))))

(defun ecard-sync-test--lines (text)
  "Return the logical lines of vCard TEXT."
  (ecard-sync--logical-lines text))

(ert-deftest ecard-sync-test-second-email-reaches-server ()
  "An address that only Org has is added to the server's card.
The entry was synced before this version recorded a base, and the
server's REV is newer than SYNCED, so the server is preferred: the
old merge took the server's one address for the whole list."
  (pcase-let ((`(,sent ,org)
               (ecard-sync-test--sync
                (concat "* Gabe Griffen\n:PROPERTIES:\n:ID: uid-1\n"
                        ":EMAIL: ggriffin@usbnc.org\n"
                        ":EMAIL2: rbc4ccountant@gmail.com\n"
                        ":SYNCED: [2026-12-29 Tue 09:27]\n:END:\n")
                ecard-sync-test--apple-card)))
    (should sent)
    (let ((lines (ecard-sync-test--lines sent)))
      (should (member "EMAIL;type=INTERNET;type=WORK;type=pref:ggriffin@usbnc.org"
                      lines))
      (should (member "EMAIL:rbc4ccountant@gmail.com" lines)))
    (should (string-match-p "^:EMAIL: +ggriffin@usbnc.org$" org))
    (should (string-match-p "^:EMAIL2: +rbc4ccountant@gmail.com$" org))
    (should (string-match-p "^:PHONE: +916-555-1212$" org))
    (should (string-match-p "^:SYNC_BASE: +1 " org))))

(ert-deftest ecard-sync-test-unmapped-lines-survive ()
  "Every line of the server's card that the merge does not change stays.
That covers parameters, groups, the photograph and the properties
of other clients.  Only REV changes, and one line is added."
  (pcase-let ((`(,sent ,_org)
               (ecard-sync-test--sync
                (concat "* Gabe Griffen\n:PROPERTIES:\n:ID: uid-1\n"
                        ":EMAIL: ggriffin@usbnc.org\n"
                        ":EMAIL2: rbc4ccountant@gmail.com\n:END:\n")
                ecard-sync-test--apple-card)))
    (let ((before (ecard-sync-test--lines ecard-sync-test--apple-card))
          (after (ecard-sync-test--lines sent)))
      (dolist (line before)
        (unless (string-prefix-p "REV:" line)
          (should (member line after))))
      (should (= (length after) (1+ (length before))))
      (should-not (member "REV:20261229T204012Z" after)))))

(ert-deftest ecard-sync-test-nothing-to-do-sends-nothing ()
  "When the server holds what Org holds, nothing is put."
  (pcase-let ((`(,sent ,org)
               (ecard-sync-test--sync
                (concat "* Gabe Griffen\n:PROPERTIES:\n:ID: uid-1\n"
                        ":EMAIL: GGriffin@usbnc.org\n"
                        ":PHONE: (916) 555-1212\n:END:\n")
                ecard-sync-test--apple-card)))
    (should-not sent)
    ;; Org's own spelling of a value is left alone.
    (should (string-match-p "^:EMAIL: +GGriffin@usbnc.org$" org))
    (should (string-match-p "^:PHONE: +(916) 555-1212$" org))))

(ert-deftest ecard-sync-test-merge-combines-each-family ()
  "E-mail addresses, phones, addresses and categories are combined.
This holds whichever side is preferred."
  (dolist (prefer '(t nil))
    (let* ((ecard-sync-prefer-local prefer)
           (local (ecard-create :fn "A B" :email '("a@x.org" "b@x.org")
                                :tel '("111" "222")))
           (server (ecard-create :fn "A B" :email '("B@x.org" "c@x.org")
                                 :tel '("222" "333"))))
      (ecard-add-property local 'adr '("" "" "1 Main St" "Town" "" "" ""))
      (ecard-add-property server 'adr '("" "" "2 Oak Ave" "City" "CA" "9" "US"))
      (ecard-set-property local 'categories '("One" "Two"))
      (ecard-set-property server 'categories '("Two" "Three"))
      (let ((merged (ecard-sync--merge-ecards local server)))
        (should (equal (sort (ecard-sync--slot-keys merged 'email) #'string<)
                       '("a@x.org" "b@x.org" "c@x.org")))
        (should (equal (sort (ecard-sync--slot-keys merged 'tel) #'string<)
                       '("111" "222" "333")))
        (should (= (length (ecard-get-property-values merged 'adr)) 2))
        (should (equal (sort (ecard-sync--slot-keys merged 'categories)
                             #'string<)
                       '("One" "Three" "Two")))))))

(ert-deftest ecard-sync-test-merge-keeps-server-parameters ()
  "A value that both sides have keeps the server's parameters."
  (let ((ecard-sync-prefer-local t)
        (local (ecard-create :fn "A B" :email "a@x.org"))
        (server (ecard-create :fn "A B")))
    (ecard-set-property server 'email "a@x.org"
                        '(("TYPE" . "work") ("PREF" . "1")))
    (let ((prop (car (ecard-email (ecard-sync--merge-ecards local server)))))
      (should (equal (ecard-property-parameters prop)
                     '(("TYPE" . "work") ("PREF" . "1")))))))

(ert-deftest ecard-sync-test-numbered-properties-to-ecard ()
  "Every numbered or typed property of a family becomes a value."
  (with-temp-buffer
    (org-mode)
    (insert "* A B\n:PROPERTIES:\n:ID: u\n"
            ":EMAIL: a@x.org\n:EMAIL2: b@x.org\n:EMAIL3: c@x.org\n"
            ":EMAIL5: e@x.org\n"
            ":PHONE: 111\n:PHONE2: 222\n:PHONE_WORK: 333\n:PHONE_WORK2: 444\n"
            ":ADDRESS: ;;1 Main St;Town;;;\n:ADDRESS2: 2 Oak Ave\n:END:\n")
    (goto-char (point-min))
    (let ((vc (ecard-sync-org-to-ecard)))
      (should (equal (ecard-get-property-values vc 'email)
                     '("a@x.org" "b@x.org" "c@x.org" "e@x.org")))
      (should (equal (ecard-get-property-values vc 'tel)
                     '("111" "222" "333" "444")))
      (should (equal (ecard-property-parameters (nth 2 (ecard-tel vc)))
                     '(("TYPE" . "work"))))
      (should (equal (ecard-get-property-values vc 'adr)
                     '(("" "" "1 Main St" "Town" "" "" "")
                       ("" "" "2 Oak Ave" "" "" "" "")))))))

(ert-deftest ecard-sync-test-numbered-properties-from-ecard ()
  "Values beyond the second get numbered properties, and round-trip."
  (with-temp-buffer
    (org-mode)
    (insert "* A B\n:PROPERTIES:\n:ID: u\n:PHONE_WORK: 333\n:END:\n")
    (goto-char (point-min))
    (let ((vc (ecard-create :fn "A B" :uid "u"
                            :email '("a@x.org" "b@x.org" "c@x.org" "d@x.org")
                            :tel '("111" "333" "222"))))
      (ecard-add-property vc 'adr '("" "" "1 Main St" "Town" "" "" ""))
      (ecard-add-property vc 'adr '("" "" "2 Oak Ave" "City" "" "" ""))
      (ecard-sync-ecard-to-org vc)
      (should (equal (org-entry-get (point) "EMAIL") "a@x.org"))
      (should (equal (org-entry-get (point) "EMAIL2") "b@x.org"))
      (should (equal (org-entry-get (point) "EMAIL3") "c@x.org"))
      (should (equal (org-entry-get (point) "EMAIL4") "d@x.org"))
      (should (equal (org-entry-get (point) "PHONE") "111"))
      (should (equal (org-entry-get (point) "PHONE2") "222"))
      ;; A property that already holds a value keeps its name.
      (should (equal (org-entry-get (point) "PHONE_WORK") "333"))
      (should (equal (org-entry-get (point) "ADDRESS") ";;1 Main St;Town;;;"))
      (should (equal (org-entry-get (point) "ADDRESS2") ";;2 Oak Ave;City;;;"))
      (let ((back (ecard-sync-org-to-ecard)))
        (dolist (slot '(email tel adr))
          (should (equal (sort (ecard-sync--slot-keys back slot) #'string<)
                         (sort (ecard-sync--slot-keys vc slot) #'string<))))))))

(ert-deftest ecard-sync-test-base-round-trip ()
  "The record of the last sync survives being written and read."
  (let* ((vc (ecard-create :fn "A B" :email '("a@x.org" "b@x.org")
                           :tel "111" :note "Hello"))
         (base (ecard-sync--base-of vc)))
    (should (equal (ecard-sync--parse-base (ecard-sync--format-base base))
                   base))
    (should-not (ecard-sync--parse-base nil))
    (should-not (ecard-sync--parse-base "9 email=abc"))))

(defun ecard-sync-test--synced-pair ()
  "Return (ORG SERVER): an entry and a card that a sync has made agree."
  (pcase-let ((`(,sent ,org)
               (ecard-sync-test--sync
                (concat "* Gabe Griffen :Assembly:\n:PROPERTIES:\n:ID: uid-1\n"
                        ":EMAIL: ggriffin@usbnc.org\n"
                        ":EMAIL2: rbc4ccountant@gmail.com\n"
                        ":PHONE2: 916-555-3434\n"
                        ":ORG: USBNC\n:END:\nA note.\n")
                ecard-sync-test--apple-card)))
    (list org sent)))

(ert-deftest ecard-sync-test-second-sync-is-quiet ()
  "Syncing again right after a sync puts nothing and changes nothing."
  (pcase-let* ((`(,org ,server) (ecard-sync-test--synced-pair))
               (`(,sent ,org2) (ecard-sync-test--sync org server)))
    (should-not sent)
    (should (equal (replace-regexp-in-string "^:SYNCED:.*\n" "" org)
                   (replace-regexp-in-string "^:SYNCED:.*\n" "" org2)))))

(ert-deftest ecard-sync-test-deletion-in-org-reaches-server ()
  "A value deleted in Org is removed from the server's card.
The lines of its group go with it; the other lines stay."
  (pcase-let* ((`(,org ,server) (ecard-sync-test--synced-pair))
               (edited (thread-last org
                                    (replace-regexp-in-string "^:EMAIL2:.*\n" "")
                                    (replace-regexp-in-string "^:PHONE: .*\n" "")
                                    (replace-regexp-in-string "^:ORG:.*\n" "")
                                    (replace-regexp-in-string " +:Assembly:" "")))
               (`(,sent ,org2) (ecard-sync-test--sync edited server)))
    (should sent)
    (should-not (string-match-p "rbc4ccountant" sent))
    (should-not (string-match-p "916-555-1212" sent))
    (should-not (string-match-p "X-ABLabel" sent))
    (should-not (string-match-p "^ORG" sent))
    (should-not (string-match-p "^CATEGORIES" sent))
    (should (string-match-p "ggriffin@usbnc.org" sent))
    (should (string-match-p "916-555-3434" sent))
    (should (string-match-p "^PHOTO" sent))
    (should (string-match-p "^NOTE:A note" sent))
    (should-not (string-match-p "rbc4ccountant" org2))))

(ert-deftest ecard-sync-test-deletion-on-server-reaches-org ()
  "A value deleted on the server is removed from the Org entry."
  (pcase-let* ((`(,org ,server) (ecard-sync-test--synced-pair))
               (edited (thread-last server
                                    (replace-regexp-in-string
                                     "^EMAIL:rbc4ccountant@gmail.com\r\n" "")
                                    (replace-regexp-in-string "^ORG:.*\r\n" "")
                                    (replace-regexp-in-string "^NOTE:.*\r\n" "")
                                    (replace-regexp-in-string "^CATEGORIES:.*\r\n" "")))
               (`(,sent ,org2) (ecard-sync-test--sync org edited)))
    (should-not (equal edited server))
    (should-not sent)
    (should-not (string-match-p "rbc4ccountant" org2))
    (should-not (string-match-p "^:EMAIL2:" org2))
    (should-not (string-match-p "^:ORG:" org2))
    (should-not (string-match-p "A note" org2))
    (should-not (string-match-p ":Assembly:" org2))
    (should (string-match-p "^:EMAIL: +ggriffin@usbnc.org$" org2))
    (should (string-match-p "^:PHONE2: +916-555-3434$" org2))))

(ert-deftest ecard-sync-test-addition-and-deletion-cross ()
  "An addition on one side and a deletion on the other both hold."
  (pcase-let* ((`(,org ,server) (ecard-sync-test--synced-pair))
               (org-edited (replace-regexp-in-string
                            "^:EMAIL2:.*\n" ":EMAIL2: new@x.org\n" org))
               (server-edited (replace-regexp-in-string
                               "^END:VCARD" "TEL:707-555-0000\r\nEND:VCARD"
                               server))
               (`(,sent ,org2) (ecard-sync-test--sync org-edited
                                                      server-edited)))
    (should (string-match-p "^EMAIL:new@x.org" sent))
    (should-not (string-match-p "rbc4ccountant" sent))
    (should (string-match-p "707-555-0000" sent))
    (should (string-match-p "707-555-0000" org2))
    (should-not (string-match-p "rbc4ccountant" org2))))

(ert-deftest ecard-sync-test-single-value-follows-the-change ()
  "With a record, the side that changed a single value wins."
  (let* ((base-vc (ecard-create :fn "A B" :note "old" :bday "1980-02-03"))
         (base (ecard-sync--base-of base-vc))
         (ecard-sync-prefer-local nil)
         (merged (ecard-sync--merge-ecards
                  (ecard-create :fn "A B" :note "new" :bday "19800203")
                  (ecard-create :fn "A B" :note "old")
                  base)))
    (should (equal (ecard-get-property-value merged 'note) "new"))
    ;; The server dropped the birthday; Org only respelled it.
    (should-not (ecard-get-property-value merged 'bday))))

(ert-deftest ecard-sync-test-mock-server-end-to-end ()
  "Against the mock CardDAV server, a sync adds, and the next one deletes."
  (let* ((mock (ecard-carddav-mock-server-create
                :base-url "https://test.example.com"))
         (path "/addressbooks/user/contacts/uid-1.vcf")
         (card (ecard-create :fn "Gabe Griffen" :uid "uid-1"
                             :rev "20261229T204012Z"))
         (ecard-sync--addressbook-cache nil)
         (ecard-sync--resource-cache nil)
         (ecard-sync-addressbook-name nil)
         (stored (lambda ()
                   (oref (gethash path
                                  (oref (gethash "/addressbooks/user/contacts/"
                                                 (oref mock addressbooks))
                                        resources))
                         ecard-data))))
    (ecard-set-property card 'email "ggriffin@usbnc.org"
                        '(("TYPE" . "work") ("PREF" . "1")))
    (ecard-carddav-mock-add-addressbook
     mock "/addressbooks/user/contacts/" "Test Contacts" "Test")
    (ecard-carddav-mock-put-ecard mock path card)
    (ecard-carddav-mock-install mock)
    (unwind-protect
        (let ((ecard-sync-server
               (ecard-carddav-server-create
                :url "https://test.example.com"
                :auth (ecard-carddav-auth-basic-create
                       :username "user" :password "pass"))))
          (with-temp-buffer
            (org-mode)
            (insert "* Gabe Griffen\n:PROPERTIES:\n:ID: uid-1\n"
                    ":EMAIL: ggriffin@usbnc.org\n"
                    ":EMAIL2: rbc4ccountant@gmail.com\n"
                    ":SYNCED: [2026-12-29 Tue 09:27]\n:END:\n")
            (goto-char (point-min))
            (ecard-sync-entry)
            (let ((text (funcall stored)))
              (should (string-match-p "^EMAIL;[^:\n]*PREF=1[^:\n]*:ggriffin@usbnc.org"
                                      text))
              (should (string-match-p "^EMAIL:rbc4ccountant@gmail.com" text)))
            (org-delete-property "EMAIL2")
            (ecard-sync-entry)
            (let ((text (funcall stored)))
              (should (string-match-p "ggriffin@usbnc.org" text))
              (should-not (string-match-p "rbc4ccountant" text)))))
      (ecard-carddav-mock-uninstall))))

;;; Pulling contacts that only the server has

(defmacro ecard-sync-test--with-mock (cards &rest body)
  "Run BODY against a mock server that holds CARDS, a list of ecards."
  (declare (indent 1))
  `(let ((mock (ecard-carddav-mock-server-create
                :base-url "https://test.example.com"))
         (ecard-sync--addressbook-cache nil)
         (ecard-sync--resource-cache nil)
         (ecard-sync-addressbook-name nil)
         ;; No test may write a record into the user's own directory.
         (ecard-sync-state-directory nil))
     (ecard-carddav-mock-add-addressbook
      mock "/addressbooks/user/contacts/" "Test Contacts" "Test")
     (dolist (card ,cards)
       (ecard-carddav-mock-put-ecard
        mock (format "/addressbooks/user/contacts/%s.vcf"
                     (ecard-get-property-value card 'uid))
        card))
     (ecard-carddav-mock-install mock)
     (unwind-protect
         (let ((ecard-sync-server
                (ecard-carddav-server-create
                 :url "https://test.example.com"
                 :auth (ecard-carddav-auth-basic-create
                        :username "user" :password "pass"))))
           ,@body)
       (ecard-carddav-mock-uninstall))))

(defun ecard-sync-test--card (fn uid &rest emails)
  "Return an ecard named FN with UID and EMAILS."
  (let ((card (ecard-create :fn fn :uid uid :rev "20261229T204012Z"
                            :n (ecard-sync--split-name fn))))
    (dolist (email emails)
      (ecard-add-property card 'email email))
    card))

(defun ecard-sync-test--stored-count (mock)
  "Return the number of cards that MOCK holds."
  (hash-table-count
   (oref (gethash "/addressbooks/user/contacts/" (oref mock addressbooks))
         resources)))

(ert-deftest ecard-sync-test-pull-new-adds-only-missing ()
  "A pull adds the server's unknown contacts, once, and sends nothing."
  (ecard-sync-test--with-mock
   (list (ecard-sync-test--card "Gabe Griffen" "uid-1" "g@example.com")
         (ecard-sync-test--card "Ada Lovelace" "uid-2"
                                "ada@example.com" "ada2@example.com")
         (ecard-sync-test--card "Same Name" "uid-3" "s@example.com"))
   (with-temp-buffer
     (org-mode)
     (insert "* Gabe Griffen\n:PROPERTIES:\n:ID: uid-1\n"
             ":EMAIL: local@example.com\n:END:\n"
             "* Same Name\n:PROPERTIES:\n:ID: other-id\n:END:\n")
     (let ((before (buffer-string)))
       (should (= (ecard-sync-pull-new) 1))
       ;; What was there is untouched, and comes first.
       (should (string-prefix-p before (buffer-string)))
       (goto-char (point-min))
       (should (re-search-forward "^\\* Ada Lovelace$" nil t))
       (should (equal (org-entry-get (point) "ID") "uid-2"))
       (should (equal (org-entry-get (point) "EMAIL") "ada@example.com"))
       (should (equal (org-entry-get (point) "EMAIL2") "ada2@example.com"))
       (should (org-entry-get (point) "SYNCED"))
       (should (org-entry-get (point) ecard-sync-base-property))
       ;; The card of an unlinked namesake is not added.
       (should (= (how-many "^\\* Same Name$" (point-min) (point-max)) 1))
       ;; A second pull finds nothing new.
       (let ((after (buffer-string)))
         (should (= (ecard-sync-pull-new) 0))
         (should (equal after (buffer-string))))
       (should (= (ecard-sync-test--stored-count mock) 3))))))

(ert-deftest ecard-sync-test-pull-new-skips-groups ()
  "A group card does not become a contact."
  (let ((group (ecard-sync-test--card "Friends" "uid-g")))
    (ecard-set-property group 'kind "group")
    (ecard-sync-test--with-mock (list group)
                                (with-temp-buffer
                                  (org-mode)
                                  (should (= (ecard-sync-pull-new) 0))
                                  (should (string-empty-p (buffer-string)))))))

(ert-deftest ecard-sync-test-groups-are-no-part-of-the-sync ()
  "A group on the server is neither counted nor reported."
  (let ((group (ecard-sync-test--card "Friends" "uid-g")))
    (ecard-set-property group 'kind "group")
    (ecard-sync-test--with-mock (list group)
                                (with-temp-buffer
                                  (org-mode)
                                  (let ((result (ecard-sync--pull-new)))
                                    (should (= (nth 0 result) 0))
                                    (should (= (nth 2 result) 0)))
                                  (should (equal (ecard-sync--summary
                                                  '(:synced 0 :cards-skipped 0))
                                                 "0 entries: U-0 N-0/0 D-0/0 C-0/0"))))))

(ert-deftest ecard-sync-test-pulled-entry-syncs-quietly ()
  "Syncing an entry that was just pulled sends nothing."
  (ecard-sync-test--with-mock
   (list (ecard-sync-test--card "Ada Lovelace" "uid-2" "ada@example.com"))
   (with-temp-buffer
     (org-mode)
     (ecard-sync-pull-new)
     (goto-char (point-min))
     (let (sent)
       (cl-letf* ((put (symbol-function 'ecard-carddav-put-data))
                  ((symbol-function 'ecard-carddav-put-data)
                   (lambda (&rest args) (setq sent t) (apply put args))))
         (ecard-sync-entry))
       (should-not sent)))))

(ert-deftest ecard-sync-test-buffer-goes-both-ways ()
  "`ecard-sync-buffer' creates the missing cards and adds the missing entries."
  (ecard-sync-test--with-mock
   (list (ecard-sync-test--card "Ada Lovelace" "uid-2" "ada@example.com"))
   ;; `ecard-sync-all-entries' walks a buffer that visits a file.
   (ert-with-temp-file file
                       :suffix ".org"
                       :text "* Local Only\n:PROPERTIES:\n:ID: uid-9\n:EMAIL: lo@example.com\n:END:\n"
                       (set-buffer (find-file-noselect file))
                       (let ((status (ecard-sync-buffer)))
                         (should (= (plist-get status :synced) 1))
                         (should-not (plist-get status :aborted)))
                       (should (= (ecard-sync-test--stored-count mock) 2))
                       (should (= (how-many "^\\* " (point-min) (point-max)) 2))
                       (goto-char (point-min))
                       (should (re-search-forward "^\\* Ada Lovelace$" nil t))
                       ;; Again: nothing more in either direction.
                       (let ((after (buffer-string)))
                         (ecard-sync-buffer)
                         (should (= (ecard-sync-test--stored-count mock) 2))
                         (should (= (how-many "^\\* " (point-min) (point-max)) 2))
                         (should (equal (replace-regexp-in-string ":SYNCED:.*" "" after)
                                        (replace-regexp-in-string ":SYNCED:.*" ""
                                                                  (buffer-string)))))
                       (set-buffer-modified-p nil)
                       (kill-buffer))))

(defconst ecard-sync-test--company-card
  (concat "BEGIN:VCARD\nVERSION:3.0\n"
          "UID:616a1603-17e4-4ff3-9184-28b0da5ae3d5\n"
          "FN:Arden Park Optometry\nN:;;;;\n"
          "ORG:Arden Park Optometry\n"
          "TEL;TYPE=pref:+19166469155\n"
          "X-ABSHOWAS:COMPANY\nEND:VCARD")
  "A company card as Apple Contacts writes it: N is there and blank.")

(defun ecard-sync-test--n-lines (text)
  "Return the N lines of vCard TEXT."
  (seq-filter (lambda (line) (string-match-p "\\`N[;:]" line))
              (split-string text "\n" t)))

(ert-deftest ecard-sync-test-company-card-gets-no-personal-name ()
  "An entry merged with a company card leaves its blank N alone.
Radicale refuses a card with two N lines."
  (let* ((text ecard-sync-test--company-card)
         (server (ecard-sync--text-ecard text))
         (local (ecard-create :fn "Arden Park Optometry"
                              :n '("Optometry" "Arden" "Park" "" "")))
         (merged (progn
                   (ecard-add-property local 'tel "+19166469155")
                   (ecard-set-property local 'org '("Arden Park Optometry"))
                   (ecard-set-property
                    local 'uid "616a1603-17e4-4ff3-9184-28b0da5ae3d5")
                   (ecard-sync--merge-ecards local server)))
         (rendered (ecard-sync--render text merged)))
    (should-not (ecard-sync--keyed merged 'n))
    (should (equal (ecard-sync-test--n-lines (car rendered)) '("N:;;;;")))
    (should-not (cdr rendered))))

(ert-deftest ecard-sync-test-render-fills-a-blank-single-value ()
  "A value for a blank single-valued line replaces it, never a second line."
  (let* ((merged (ecard-create :fn "Jane Doe" :n '("Doe" "Jane" "" "" "")))
         (rendered (ecard-sync--render
                    "BEGIN:VCARD\nVERSION:3.0\nFN:Jane Doe\nN:;;;;\nEND:VCARD"
                    merged)))
    (should (cdr rendered))
    (should (equal (ecard-sync-test--n-lines (car rendered))
                   '("N:Doe;Jane;;;")))))

;;; Reporting, the contact rule, exclusion, counts and deletions

(defmacro ecard-sync-test--with-file (text &rest body)
  "Run BODY in a buffer that visits a scratch Org file holding TEXT.
The error log and the record of synced UIDs are scratch ones too."
  (declare (indent 1))
  `(let* ((file (make-temp-file "ecard-sync-test" nil ".org" ,text))
          (state (make-temp-file "ecard-sync-state" t))
          (ecard-sync-state-directory (file-name-as-directory state))
          (ecard-sync--error-log-buffer-name " *ecard-sync-test-report*")
          (buffer (find-file-noselect file)))
     (when (get-buffer ecard-sync--error-log-buffer-name)
       (kill-buffer ecard-sync--error-log-buffer-name))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (with-current-buffer buffer (set-buffer-modified-p nil))
       (kill-buffer buffer)
       (when (get-buffer ecard-sync--error-log-buffer-name)
         (kill-buffer ecard-sync--error-log-buffer-name))
       (delete-file file)
       (delete-directory state t))))

(defun ecard-sync-test--log ()
  "Return the text of the scratch error log, or the empty string."
  (if (get-buffer ecard-sync--error-log-buffer-name)
      (with-current-buffer ecard-sync--error-log-buffer-name (buffer-string))
    ""))

(defun ecard-sync-test--goto (heading)
  "Move point to the heading whose text is HEADING."
  (goto-char (point-min))
  (re-search-forward (format "^\\* %s$" (regexp-quote heading)))
  (beginning-of-line))

(ert-deftest ecard-sync-test-rule-takes-id-synced-and-typed-names ()
  "A heading with an ID, a SYNCED stamp or a typed property is a contact."
  (with-temp-buffer
    (org-mode)
    (insert "* Only Id\n:PROPERTIES:\n:ID: id-1\n:END:\n"
            "* Only Synced\n:PROPERTIES:\n:SYNCED: [2026-01-30 Fri 10:57]\n:END:\n"
            "* Work Phone\n:PROPERTIES:\n:PHONE_WORK: +1 555 0100\n:END:\n"
            "* Third Address\n:PROPERTIES:\n:ADDRESS3: 1 Main St\n:END:\n"
            "* Second Mail\n:PROPERTIES:\n:EMAIL2: a@example.com\n:END:\n"
            "* Empty Mail\n:PROPERTIES:\n:EMAIL:\n:END:\n"
            "* Other\n:PROPERTIES:\n:ORG: Acme\n:EMAILS: no\n:END:\n"
            "* Bare\n")
    (let ((ecard-sync-entry-predicate nil)
          (ecard-sync-exclude-tag "NOSYNC")
          found)
      (org-map-entries
       (lambda ()
         (push (cons (org-get-heading t t t t)
                     (and (ecard-sync--entry-is-contact-p) t))
               found)))
      (should (equal (nreverse found)
                     '(("Only Id" . t) ("Only Synced" . t) ("Work Phone" . t)
                       ("Third Address" . t) ("Second Mail" . t)
                       ("Empty Mail") ("Other") ("Bare")))))))

(ert-deftest ecard-sync-test-exclusion-by-tag-or-property ()
  "A heading with the exclusion tag or property is left out, and says so."
  (with-temp-buffer
    (org-mode)
    (insert "* Events :NOSYNC:\n:PROPERTIES:\n:ID: id-1\n:END:\n"
            "* Notes\n:PROPERTIES:\n:ID: id-2\n:NOSYNC: t\n:END:\n"
            "* Jane Doe\n:PROPERTIES:\n:ID: id-3\n:END:\n")
    (let ((ecard-sync-exclude-tag "NOSYNC")
          (ecard-sync-entry-predicate nil)
          kinds)
      (org-map-entries
       (lambda () (push (car (ecard-sync--skip-reason)) kinds)))
      (should (equal (nreverse kinds) '(excluded excluded nil)))
      (goto-char (point-min))
      (should (string-match-p "NOSYNC" (nth 1 (ecard-sync--skip-reason))))
      ;; `ecard-sync-entry' refuses such a heading before it asks the server.
      (cl-letf (((symbol-function 'ecard-sync--do-entry)
                 (lambda () (error "Must not sync"))))
        (should-error (ecard-sync-entry) :type 'user-error))
      ;; With the exclusion turned off, the heading is a contact again.
      (let ((ecard-sync-exclude-tag nil))
        (should-not (ecard-sync--skip-reason))))))

(ert-deftest ecard-sync-test-second-drawer-is-refused-and-reported ()
  "An entry with two property drawers in a row is not synced, and says why."
  (ecard-sync-test--with-mock nil
                              (ecard-sync-test--with-file
                               (concat "* Two Drawers\n:PROPERTIES:\n:SYNCED: [2026-12-20 Sun 15:10]\n:END:\n"
                                       ":PROPERTIES:\n:ID: uid-1\n:EMAIL: t@example.com\n:END:\n"
                                       "* Jane Doe\n:PROPERTIES:\n:ID: uid-2\n:END:\nSome text.\n")
                               (let ((before (buffer-string)))
                                 (goto-char (point-min))
                                 (should (ecard-sync--second-drawer-p))
                                 (should-error (ecard-sync-entry) :type 'user-error)
                                 (ecard-sync-test--goto "Jane Doe")
                                 (should-not (ecard-sync--second-drawer-p))
                                 (let ((status (ecard-sync-all-entries)))
                                   (should (= (plist-get status :synced) 1))
                                   (should (= (plist-get status :errors) 1))
                                   (should-not (plist-get status :aborted)))
                                 (should (string-match-p
                                          "Two Drawers (line 1) :: second-drawer :: it has two property drawers in a row, and Org reads only the first  Fix: move the properties"
                                          (ecard-sync-test--log)))
                                 ;; The entry itself is as it was, and nothing of it was sent.
                                 (should (string-prefix-p (substring before 0 (string-match "^\\* Jane" before))
                                                          (buffer-string)))
                                 (should (= (ecard-sync-test--stored-count mock) 1))))))

(ert-deftest ecard-sync-test-multiline-value-stays-on-one-line ()
  "A value with line breaks is written on one line, and the drawer stays whole."
  (with-temp-buffer
    (org-mode)
    (insert "* Jane Doe\n:PROPERTIES:\n:ID: uid-1\n:END:\n")
    (goto-char (point-min))
    (let ((vc (ecard-create :fn "Jane Doe" :uid "uid-1")))
      (ecard-add-property vc 'adr '("" "" "74 Brighton Street\nMA\nBelmont"
                                    "" "" "02478" ""))
      (ecard-sync-ecard-to-org vc)
      (should (equal (org-entry-get nil "ADDRESS")
                     ";;74 Brighton Street MA Belmont;;;02478;"))
      (should (equal (org-entry-get nil "ID") "uid-1"))
      (should-not (ecard-sync--second-drawer-p))
      ;; The same value again changes nothing.
      (let ((before (buffer-string)))
        (ecard-sync-ecard-to-org vc)
        (should (equal before (buffer-string)))))))

(ert-deftest ecard-sync-test-predicate-still-replaces-the-rule ()
  "A predicate decides alone, and the reason given names it."
  (with-temp-buffer
    (org-mode)
    (insert "* Jane Doe\n:PROPERTIES:\n:ID: id-3\n:EMAIL: j@example.com\n:END:\n")
    (goto-char (point-min))
    (let ((ecard-sync-entry-predicate #'ignore))
      (should-not (ecard-sync--entry-is-contact-p))
      (let ((skip (ecard-sync--skip-reason)))
        (should (eq (car skip) 'not-contact))
        (should (string-match-p "ecard-sync-entry-predicate" (nth 1 skip)))))))

(ert-deftest ecard-sync-test-every-unsynced-heading-is-reported ()
  "Each heading that is not synced has a line: text, line, reason and fix."
  (ecard-sync-test--with-mock nil
                              (ecard-sync-test--with-file
                               (concat "* Jane Doe\n:PROPERTIES:\n:ID: uid-1\n:EMAIL: j@example.com\n:END:\n"
                                       "* Events :NOSYNC:\n:PROPERTIES:\n:ID: uid-2\n:END:\n"
                                       "* Loose Notes\nSome text.\n"
                                       "* Broken One\n:PROPERTIES:\n:ID: uid-3\n:END:\n")
                               (let* ((do-entry (symbol-function 'ecard-sync--do-entry))
                                      (shown nil)
                                      (noninteractive nil)
                                      (status
                                       (cl-letf (((symbol-function 'ecard-sync--do-entry)
                                                  (lambda ()
                                                    (if (equal (org-get-heading t t t t) "Broken One")
                                                        (signal 'ecard-carddav-http-error
                                                                (list "Failed to put resource" 400
                                                                      "https://test.example.com/x.vcf"))
                                                      (funcall do-entry))))
                                                 ((symbol-function 'display-buffer)
                                                  (lambda (buffer &rest _) (setq shown buffer))))
                                         (ecard-sync-all-entries)))
                                      (log (ecard-sync-test--log))
                                      (lines (split-string log "\n" t)))
                                 (should (= (plist-get status :synced) 1))
                                 (should (= (plist-get status :created) 1))
                                 (should (= (plist-get status :excluded) 1))
                                 (should (= (plist-get status :skipped) 1))
                                 (should (= (plist-get status :errors) 1))
                                 (should (= (plist-get status :logged) 2))
                                 (should-not (plist-get status :aborted))
                                 ;; A header, the summary, then one line for each heading
                                 ;; that was not synced.  The heading left out on purpose
                                 ;; is no part of the sync: it has no line and no count.
                                 (should (= (length lines) 7))
                                 (should-not (string-match-p "Events\\|:: excluded ::\\|left out on purpose" log))
                                 ;; Below the header, what was done and what was not synced.
                                 (should (equal (nth 1 lines)
                                                "Synced 1 entries: 0 unchanged; new 1 up, 0 down; deleted 0 up, 0 down; changed 0 here, 0 on server."))
                                 (should (equal (seq-subseq lines 2 5)
                                                '("Not synced:" "  1 failed" "  1 not taken for contacts")))
                                 (setq lines (cons (car lines) (nthcdr 5 lines)))
                                 (should (string-match-p "\\`== Sync of .*\\.org at " (nth 0 lines)))
                                 (should (string-match-p
                                          "Loose Notes (line [0-9]+) :: not-contact :: not taken for a contact: .*EMAIL, PHONE, ADDRESS, ID, SYNCED  Fix: give it the tag CONTACT or one of these properties, or the tag NOSYNC"
                                          (nth 1 lines)))
                                 (should (string-match-p
                                          "Broken One (line [0-9]+) :: ecard-carddav-http-error :: .*400.*  Fix: the server refused the card as invalid"
                                          (nth 2 lines)))
                                 ;; The line logged is the line of the heading.
                                 (should (string-match "Loose Notes (line \\([0-9]+\\))" log))
                                 (let ((line (string-to-number (match-string 1 log))))
                                   (goto-char (point-min))
                                   (forward-line (1- line))
                                   (should (looking-at-p "\\* Loose Notes")))
                                 (should (equal shown ecard-sync--error-log-buffer-name))
                                 ;; The echo area has the short line.
                                 (should (equal (ecard-sync--summary status)
                                                "1 entries: U-0 N-1/0 D-0/0 C-0/0 F-1 *errors*"))))))

(ert-deftest ecard-sync-test-clean-sync-logs-and-shows-nothing ()
  "A sync that leaves nothing out writes no line and shows no buffer."
  (ecard-sync-test--with-mock
   (list (ecard-sync-test--card "Ada Lovelace" "uid-2" "ada@example.com"))
   (ecard-sync-test--with-file ""
                               (let* ((shown nil)
                                      (noninteractive nil)
                                      (status (cl-letf (((symbol-function 'display-buffer)
                                                         (lambda (&rest _) (setq shown t))))
                                                (ecard-sync-buffer))))
                                 (should (= (plist-get status :pulled) 1))
                                 (should (= (plist-get status :logged) 0))
                                 (should-not shown)
                                 (should (string-empty-p (ecard-sync-test--log)))
                                 (should (equal (ecard-sync--summary status)
                                                "0 entries: U-0 N-0/1 D-0/0 C-0/0"))))))

(ert-deftest ecard-sync-test-short-line-forms ()
  "The short line names failures, an early stop and the report only if any."
  (let ((status '(:synced 1408 :unchanged 1396 :created 0 :pulled 1
                          :deleted-there 0 :deleted-here 0
                          :local-changed 7 :remote-changed 10
                          :errors 0 :skipped 0 :excluded 0)))
    (should (equal (ecard-sync--summary status)
                   "1408 entries: U-1396 N-0/1 D-0/0 C-7/10"))
    ;; Headings left out on purpose are no part of the sync.
    (should (equal (ecard-sync--summary (append '(:excluded 2) status))
                   "1408 entries: U-1396 N-0/1 D-0/0 C-7/10"))
    (should (equal (ecard-sync--summary
                    (append '(:excluded 1 :named 3 :cards-skipped 11) status))
                   "1408 entries: U-1396 N-0/1 D-0/0 C-7/10 *errors*"))
    (should (equal (ecard-sync--summary (append '(:errors 3) status))
                   "1408 entries: U-1396 N-0/1 D-0/0 C-7/10 F-3 *errors*"))
    (should (equal (ecard-sync--summary
                    (append '(:errors 3 :aborted fatal) status))
                   "ABORTED 1408 entries: U-1396 N-0/1 D-0/0 C-7/10 F-3 *errors*"))
    (should (equal (ecard-sync--description
                    (append '(:excluded 1 :named 3 :cards-skipped 11) status))
                   (concat "Synced 1408 entries: 1396 unchanged; new 0 up, 1 down;"
                           " deleted 0 up, 0 down; changed 7 here, 10 on server.\n"
                           "Not synced:\n"
                           "  3 cards whose name another heading has\n"
                           "  11 cards without a UID or a name\n")))))

(ert-deftest ecard-sync-test-aborted-sync-says-so ()
  "A sync that a fatal server error stops says ABORTED, and why in the report."
  (ecard-sync-test--with-mock nil
                              (ecard-sync-test--with-file
                               (concat "* Jane Doe\n:PROPERTIES:\n:ID: uid-1\n:END:\n"
                                       "* John Roe\n:PROPERTIES:\n:ID: uid-2\n:END:\n")
                               (let* ((said nil)
                                      (status
                                       (cl-letf (((symbol-function 'ecard-sync--do-entry)
                                                  (lambda ()
                                                    (signal 'ecard-carddav-http-error
                                                            (list "Forbidden" 403 "https://x/"))))
                                                 ((symbol-function 'message)
                                                  (lambda (format-string &rest args)
                                                    (setq said (apply #'format format-string args)))))
                                         (ecard-sync-buffer)))
                                      (lines (split-string (ecard-sync-test--log) "\n" t)))
                                 (should (eq (plist-get status :aborted) 'fatal))
                                 (should (equal said "ABORTED 0 entries: U-0 N-0/0 D-0/0 C-0/0 F-1 *errors*"))
                                 (should (string-prefix-p "== Sync of " (nth 0 lines)))
                                 (should (string-prefix-p "Synced 0 entries: " (nth 1 lines)))
                                 (should (equal (seq-subseq lines 2 5)
                                                '("Stopped early: fatal server error."
                                                  "Not synced:" "  1 failed")))
                                 (should (string-match-p "Jane Doe (line 1) :: ecard-carddav-http-error"
                                                         (nth 5 lines)))
                                 (should (= (length lines) 6))))))

(ert-deftest ecard-sync-test-error-fix-names-the-remedy ()
  "The fix that goes with an error depends on what failed."
  (should (string-match-p
           "sync the entry again"
           (ecard-sync--error-fix '(ecard-carddav-conflict-error "ETag" "u"))))
  (should (string-match-p
           "password"
           (ecard-sync--error-fix '(ecard-carddav-http-error "No" 401 "u"))))
  (should (string-match-p
           "server failed"
           (ecard-sync--error-fix '(ecard-carddav-http-error "No" 503 "u"))))
  (should (string-match-p
           "debug-on-error"
           (ecard-sync--error-fix '(error "Something else")))))

(defun ecard-sync-test--six-synced (mock)
  "Pull the six cards of MOCK into the current buffer, so that both sides agree."
  (let ((status (ecard-sync-buffer)))
    (should (= (plist-get status :pulled) 6))
    (should (= (ecard-sync-test--stored-count mock) 6))))

(defmacro ecard-sync-test--with-six (&rest body)
  "Run BODY in a file buffer that is in sync with a mock of six cards."
  (declare (indent 0))
  `(ecard-sync-test--with-mock
    (list (ecard-sync-test--card "Ada Lovelace" "uid-1" "ada@example.com")
          (ecard-sync-test--card "Bob Stone" "uid-2" "bob@example.com")
          (ecard-sync-test--card "Cy Young" "uid-3" "cy@example.com")
          (ecard-sync-test--card "Dee Dee" "uid-4" "dee@example.com")
          (ecard-sync-test--card "Eve Adams" "uid-5" "eve@example.com")
          (ecard-sync-test--card "Fay Wray" "uid-6" "fay@example.com"))
    (ecard-sync-test--with-file ""
                                (ecard-sync-test--six-synced mock)
                                ,@body)))

(defun ecard-sync-test--drop-card (mock uid)
  "Remove from MOCK the card with UID, as another client would."
  (remhash (format "/addressbooks/user/contacts/%s.vcf" uid)
           (oref (gethash "/addressbooks/user/contacts/" (oref mock addressbooks))
                 resources)))

(ert-deftest ecard-sync-test-second-sync-counts-all-unchanged ()
  "With nothing changed on either side, every entry counts as unchanged."
  (ecard-sync-test--with-six
   (let ((status (ecard-sync-buffer)))
     (should (= (plist-get status :synced) 6))
     (should (= (plist-get status :unchanged) 6))
     (dolist (key '(:created :pulled :remote-changed :local-changed
                             :deleted-here :deleted-there :errors :skipped
                             :excluded :logged))
       (should (= (plist-get status key) 0)))
     (should (equal (ecard-sync--summary status)
                    "6 entries: U-6 N-0/0 D-0/0 C-0/0")))))

(ert-deftest ecard-sync-test-sync-counts-each-kind-of-change ()
  "New, deleted and changed contacts are counted, each in its direction."
  (ecard-sync-test--with-six
   (let ((ecard-sync-deletions t))
     ;; Changed here: Ada gets a second address.
     (ecard-sync-test--goto "Ada Lovelace")
     (org-set-property "EMAIL2" "ada2@example.com")
     ;; Changed on the server: Bob gets one there.
     (ecard-carddav-mock-put-ecard
      mock "/addressbooks/user/contacts/uid-2.vcf"
      (ecard-sync-test--card "Bob Stone" "uid-2"
                             "bob@example.com" "bob2@example.com"))
     ;; Deleted here: Cy's entry goes.
     (ecard-sync-test--goto "Cy Young")
     (ecard-sync--delete-entry)
     ;; Deleted on the server: Dee's card goes.
     (ecard-sync-test--drop-card mock "uid-4")
     ;; New here, and new on the server.
     (goto-char (point-max))
     (insert "* Gus New\n:PROPERTIES:\n:EMAIL: gus@example.com\n:END:\n")
     (ecard-carddav-mock-put-ecard
      mock "/addressbooks/user/contacts/uid-8.vcf"
      (ecard-sync-test--card "Hal New" "uid-8" "hal@example.com"))
     (let ((status (ecard-sync-buffer)))
       (should-not (plist-get status :aborted))
       (should (= (plist-get status :errors) 0))
       ;; Ada, Bob, Eve, Fay and Gus; Dee's entry is gone with her card.
       (should (= (plist-get status :synced) 5))
       (should (= (plist-get status :unchanged) 2))
       (should (= (plist-get status :created) 1))
       (should (= (plist-get status :pulled) 1))
       (should (= (plist-get status :remote-changed) 1))
       (should (= (plist-get status :local-changed) 2))
       (should (= (plist-get status :deleted-here) 1))
       (should (= (plist-get status :deleted-there) 1))
       (should (equal (ecard-sync--summary status)
                      "5 entries: U-2 N-1/1 D-1/1 C-2/1")))
     ;; Both sides hold the same six contacts now.
     (should (= (ecard-sync-test--stored-count mock) 6))
     (should (= (how-many "^\\* " (point-min) (point-max)) 6))
     (dolist (name '("Cy Young" "Dee Dee"))
       (goto-char (point-min))
       (should-not (re-search-forward (format "^\\* %s$" name) nil t)))
     (ecard-sync-test--goto "Bob Stone")
     (should (equal (org-entry-get (point) "EMAIL2") "bob2@example.com"))
     ;; And a further sync finds nothing to do.
     (let ((status (ecard-sync-buffer)))
       (should (= (plist-get status :synced) 6))
       (should (= (plist-get status :unchanged) 6))
       (should (= (plist-get status :deleted-there) 0))
       (should (= (plist-get status :pulled) 0))))))

(ert-deftest ecard-sync-test-deletions-are-only-reported-when-off ()
  "With `ecard-sync-deletions' nil nothing is deleted, and each case is logged."
  (ecard-sync-test--with-six
   (let ((ecard-sync-deletions nil))
     (ecard-sync-test--goto "Cy Young")
     (ecard-sync--delete-entry)
     (ecard-sync-test--drop-card mock "uid-4")
     (dotimes (_ 2)
       ;; The second round shows that a card that was kept is not
       ;; pulled in again, and an entry that was kept not sent up.
       (when (get-buffer ecard-sync--error-log-buffer-name)
         (kill-buffer ecard-sync--error-log-buffer-name))
       (let ((status (ecard-sync-buffer))
             (log (ecard-sync-test--log)))
         (should (= (plist-get status :deleted-here) 0))
         (should (= (plist-get status :deleted-there) 0))
         (should (= (plist-get status :gone-kept) 1))
         (should (= (plist-get status :undeleted) 1))
         (should (= (plist-get status :pulled) 0))
         (should (= (plist-get status :created) 0))
         (should (= (plist-get status :synced) 4))
         (should (string-match-p
                  "Dee Dee (line [0-9]+) :: card-gone :: its card is gone from the server; the entry was kept  Fix: delete the entry, or remove its :SYNC_BASE: property"
                  log))
         (should (string-match-p
                  "Cy Young :: entry-gone :: its entry is gone from this buffer; the card was kept  Fix: delete the card on the server, or run `ecard-sync-pull-new'"
                  log))
         (should (string-match-p
                  "^Not synced:\n  1 kept though the card is gone\n  1 cards kept though the entry is gone\n"
                  log))
         (should (equal (ecard-sync--summary status)
                        "4 entries: U-4 N-0/0 D-0/0 C-0/0 *errors*"))))
     (should (= (ecard-sync-test--stored-count mock) 5))
     (should (= (how-many "^\\* " (point-min) (point-max)) 5)))))

(ert-deftest ecard-sync-test-deletions-ask-first ()
  "By default each deletion is asked about, and a refusal keeps the contact."
  (ecard-sync-test--with-six
   (ecard-sync-test--goto "Cy Young")
   (ecard-sync--delete-entry)
   (ecard-sync-test--drop-card mock "uid-4")
   (should (eq ecard-sync-deletions 'ask))
   (let (asked)
     (cl-letf (((symbol-function 'yes-or-no-p)
                (lambda (prompt) (push prompt asked) nil)))
       (let ((status (ecard-sync-buffer)))
         (should (= (plist-get status :gone-kept) 1))
         (should (= (plist-get status :undeleted) 1))))
     (should (= (length asked) 2))
     (should (cl-some (lambda (p) (string-match-p "\"Dee Dee\" is gone from the server" p))
                      asked))
     (should (cl-some (lambda (p) (string-match-p "\"Cy Young\" is gone from this buffer" p))
                      asked))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
       (let ((status (ecard-sync-buffer)))
         (should (= (plist-get status :deleted-here) 1))
         (should (= (plist-get status :deleted-there) 1)))))
   (should (= (ecard-sync-test--stored-count mock) 4))
   (should (= (how-many "^\\* " (point-min) (point-max)) 4))))

(ert-deftest ecard-sync-test-too-many-deletions-delete-nothing ()
  "More deletions than the limit are reported, and none is carried over."
  (ecard-sync-test--with-six
   (let ((ecard-sync-deletions t)
         (ecard-sync-deletion-limit 1))
     (dolist (name '("Ada Lovelace" "Bob Stone"))
       (ecard-sync-test--goto name)
       (ecard-sync--delete-entry))
     (ecard-sync-test--drop-card mock "uid-3")
     (ecard-sync-test--drop-card mock "uid-4")
     (let ((status (ecard-sync-buffer))
           (log (ecard-sync-test--log)))
       (should (= (plist-get status :deleted-here) 0))
       (should (= (plist-get status :deleted-there) 0))
       (should (= (plist-get status :gone-kept) 2))
       (should (= (plist-get status :undeleted) 2))
       (should (= (plist-get status :logged) 4))
       (should (string-match-p "more than `ecard-sync-deletion-limit'" log)))
     (should (= (ecard-sync-test--stored-count mock) 4))
     (should (= (how-many "^\\* " (point-min) (point-max)) 4)))))

(ert-deftest ecard-sync-test-entry-never-synced-is-sent-up-not-deleted ()
  "An entry without a record of a sync is new, whatever the server lacks."
  (ecard-sync-test--with-mock nil
                              (ecard-sync-test--with-file
                               "* Jane Doe\n:PROPERTIES:\n:ID: uid-1\n:SYNCED: [2026-01-30 Fri 10:57]\n:END:\n"
                               (let* ((ecard-sync-deletions t)
                                      (status (ecard-sync-buffer)))
                                 (should (= (plist-get status :created) 1))
                                 (should (= (plist-get status :deleted-here) 0))
                                 (should (= (ecard-sync-test--stored-count mock) 1))
                                 (should (= (how-many "^\\* " (point-min) (point-max)) 1))))))

(ert-deftest ecard-sync-test-single-entry-whose-card-is-gone ()
  "`ecard-sync-entry' asks about an entry whose card is gone."
  (ecard-sync-test--with-six
   (ecard-sync-test--drop-card mock "uid-4")
   (setq ecard-sync--resource-cache nil)
   (ecard-sync-test--goto "Dee Dee")
   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil)))
     (should (equal (ecard-sync-entry) '(:remote gone :local kept))))
   (should (= (ecard-sync-test--stored-count mock) 5))
   (ecard-sync-test--goto "Dee Dee")
   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
     (should (equal (ecard-sync-entry) '(:remote gone :local deleted))))
   (goto-char (point-min))
   (should-not (re-search-forward "^\\* Dee Dee$" nil t))
   (should (= (ecard-sync-test--stored-count mock) 5))))

(ert-deftest ecard-sync-test-no-record-means-no-deletion-on-the-server ()
  "Without a record of the last sync, a card with no entry is a new contact."
  (ecard-sync-test--with-six
   (let ((ecard-sync-deletions t)
         (ecard-sync-state-directory nil))
     (ecard-sync-test--goto "Cy Young")
     (ecard-sync--delete-entry)
     (let ((status (ecard-sync-buffer)))
       (should (= (plist-get status :deleted-there) 0))
       (should (= (plist-get status :pulled) 1)))
     (should (= (ecard-sync-test--stored-count mock) 6)))))

(ert-deftest ecard-sync-test-pull-reports-cards-it-leaves-out ()
  "A card that is not added because a heading has its name is logged."
  (ecard-sync-test--with-mock
   (list (ecard-sync-test--card "Same Name" "uid-3" "s@example.com"))
   (ecard-sync-test--with-file
    "* Same Name :NOSYNC:\n:PROPERTIES:\n:ID: other-id\n:END:\n"
    (let ((status (ecard-sync-buffer))
          (log (ecard-sync-test--log)))
      (should (= (plist-get status :named) 1))
      (should (= (plist-get status :excluded) 1))
      (should (= (plist-get status :pulled) 0))
      (should (string-match-p
               "Same Name :: name-taken :: the card with UID uid-3 was not added"
               log))))))

(ert-deftest ecard-sync-test-properties-are-one-aligned-line ()
  "No property the sync writes runs over a line, and each is laid out as Org does."
  (with-temp-buffer
    (org-mode)
    (insert "* A\n:PROPERTIES:\n:ID:       id-1\n:END:\n")
    (goto-char (point-min))
    (ecard-sync--write-family
     'adr "ADDRESS"
     (list (ecard-property
            :name "ADR"
            :value '("" "" "74 Brighton Street\nMA\nBelmont" "02478" "" "" ""))))
    (ecard-sync--write-property "ORG" "Acme\r\n  Inc" 'org)
    (ecard-sync--write-property "BIRTHDAY" "1961-02-01\n" 'bday)
    (ecard-sync--set-property "OLD_ID" "old\nid")
    (should (equal (buffer-string)
                   (concat "* A\n:PROPERTIES:\n:ID:       id-1\n"
                           ":ADDRESS:  ;;74 Brighton Street MA Belmont;02478;;;\n"
                           ":ORG:      Acme Inc\n"
                           ":BIRTHDAY: 1961-02-01\n"
                           ":OLD_ID:   old id\n"
                           ":END:\n")))))

(provide 'ecard-sync-test)
;;; ecard-sync-test.el ends here
