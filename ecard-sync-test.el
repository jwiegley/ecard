;;; ecard-sync-test.el --- Tests for ecard-sync -*- lexical-binding: t; -*-

;; Copyright (C) 2025 John Wiegley

;; Author: John Wiegley <johnw@gnu.org>
;; Version: 1.0.0

;;; Commentary:

;; Unit tests for ecard-sync.el org-contacts synchronization.

;;; Code:

(require 'ert)
(require 'ecard)
(require 'ecard-sync)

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

(provide 'ecard-sync-test)
;;; ecard-sync-test.el ends here
