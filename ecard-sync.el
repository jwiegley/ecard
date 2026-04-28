;;; ecard-sync.el --- Sync org-contacts with CardDAV -*- lexical-binding: t; -*-

;; Copyright (C) 2025 John Wiegley

;; Author: John Wiegley <johnw@gnu.org>
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1") (ecard "1.0.0") (ecard-carddav "1.0.0"))
;; Keywords: comm, data, carddav, contacts
;; URL: https://github.com/jwiegley/dot-emacs

;;; Commentary:

;; Synchronize org-contacts entries with a CardDAV server using
;; the existing ecard-carddav infrastructure.
;;
;; Setup:
;;
;;   (require 'ecard-sync)
;;
;;   ;; Configure servers via ecard-carddav-servers (see ecard-carddav.el)
;;   ;; Then set which server/addressbook to sync with:
;;   (setq ecard-sync-server (car ecard-carddav-servers)
;;         ecard-sync-addressbook-name "contacts")
;;
;;   ;; In your org-contacts file, position on a contact and run:
;;   M-x ecard-sync-entry
;;
;; Org-contacts properties mapped:
;; - FN: headline text (formatted name)
;; - N: split from headline (structured name)
;; - EMAIL/EMAIL2: :EMAIL and :EMAIL2 properties
;; - TEL: :PHONE property
;; - ADR: :ADDRESS property (structured)
;; - ORG: :ORG property
;; - NOTE: entry body text (below property drawer)
;; - BDAY: :BIRTHDAY property
;; - GEO: :LOCATION property (lat,lon)
;; - CATEGORIES: org tags
;; - UID: org :ID property (unified identifier)
;;
;; ID Synchronization:
;; - The org :ID property is used directly as the vCard UID
;; - If a vCard already exists on the server (found by FN search),
;;   the org entry's :ID is CHANGED to match the server's UID
;; - If creating a new vCard, the existing org :ID is used as the UID

;;; Code:

(require 'ecard)
(require 'ecard-carddav)
(require 'org)
(require 'org-element)
(require 'subr-x)

(defvar url-http-data)
(defvar url-http-target-url)

;; Forward declaration so `ecard-sync--allowed-hosts-for-server'
;; (below) can read the user's configured server before its
;; `defcustom' has been seen in source order.  Without this the
;; byte-compiler emits "reference to free variable".
(defvar ecard-sync-server)

;;; Encoding fix for url.el

;; In interactive Emacs, url.el header strings may be multibyte (even
;; if ASCII-only).  url-http-create-request concatenates all headers
;; and body into one string via `concat'.  When a multibyte header is
;; concatenated with a unibyte UTF-8 body, bytes >= 0x80 in the body
;; become two-byte "eight-bit" characters, causing string-bytes >
;; length.  This triggers the Bug#23750 check:
;;   (unless (= (string-bytes request) (length request))
;;     (error "Multibyte text in HTTP request"))
;;
;; The fix: when body data is present, build headers without the body
;; (which passes the check), then reconstruct the full request as a
;; unibyte string.
;;
;; H-SYNC-1: This advice is INSTALLED ONLY during a CardDAV request
;; (via `ecard-sync--with-url-fix') and only fires when the request
;; targets a host the user has authorized.  Earlier versions installed
;; the advice globally at load time, which interposed on every other
;; library that uses `url.el' (gnus, eww, package.el, gptel, mu4e,
;; auth-source, ...).  Scoping the advice keeps the blast radius
;; bounded to the CardDAV PUT/PROPFIND/REPORT round-trip we actually
;; care about.

(defvar ecard-sync--allowed-hosts nil
  "Hosts the multibyte-fix advice is allowed to act on, per call site.
Bound dynamically by `ecard-sync--with-url-fix' to a list of hosts
extracted from the configured CardDAV server.  When non-nil, the
advice is a no-op for any URL whose host does not appear here, so
that even if the advice fires on an unrelated request that happens
to overlap our dynamic extent (a stray `url-retrieve' from a hook,
say), we leave that request alone.")

(defun ecard-sync--target-host ()
  "Return the host of the URL `url-http-create-request' is building.
Reads `url-http-target-url', which url.el binds for the duration of
the request.  Returns nil if the variable has no value or its value
cannot be parsed.

We deliberately use a `condition-case' guard rather than a `boundp'
test because `boundp' returns nil for a special variable whose
value cell has never been set, even when a caller has installed a
dynamic `let' binding around us — and url.el binds the variable
that way inside `url-http-create-request'."
  (condition-case nil
      (and url-http-target-url
           (url-host url-http-target-url))
    (error nil)))

(defun ecard-sync--should-fix-request-p ()
  "Return non-nil when the multibyte fix should rewrite the current request.
Permits the rewrite when `ecard-sync--allowed-hosts' is nil (no host
restriction in effect — caller did not configure one) or when the
target host appears in that list."
  (or (null ecard-sync--allowed-hosts)
      (let ((host (ecard-sync--target-host)))
        (and host
             (cl-some (lambda (allowed)
                        (and (stringp allowed)
                             (string-equal-ignore-case host allowed)))
                      ecard-sync--allowed-hosts)))))

(defun ecard-sync--fix-multibyte-request (orig-fn)
  "Around advice for `url-http-create-request' to prevent multibyte errors.
Builds headers separately, then appends body as a unibyte string.

The problem: `url-http-create-request' concatenates headers and body
via `concat'.  Headers are multibyte (even if ASCII-only) in
interactive Emacs.  When a unibyte UTF-8 body containing bytes
>= 0x80 is concatenated with multibyte headers, those bytes become
two-byte eight-bit characters, corrupting the data.

The fix: build headers without the body (which passes url.el's
check), encode headers to unibyte (they are ASCII), then concat
two unibyte strings so no byte promotion occurs.

Acts only when invoked through `ecard-sync--with-url-fix' for a
host the caller has authorized; otherwise simply forwards to
ORIG-FN (H-SYNC-1)."
  (let ((saved-data url-http-data))
    (if (and saved-data
             (stringp saved-data)
             (not (zerop (length saved-data)))
             (ecard-sync--should-fix-request-p))
        ;; Body data present — handle potential multibyte concat issue
        (progn
          (setq url-http-data nil)
          (unwind-protect
              (let* ((headers (funcall orig-fn))
                     ;; Ensure body is unibyte UTF-8
                     (body (if (multibyte-string-p saved-data)
                               (encode-coding-string saved-data 'utf-8)
                             saved-data))
                     (byte-count (string-bytes body))
                     ;; Build the header portion (all ASCII) and convert
                     ;; to unibyte so the concat with body stays unibyte.
                     (header-bytes
                      (encode-coding-string
                       (concat (substring headers 0 (- (length headers) 2))
                               (format "Content-length: %d\r\n" byte-count)
                               "\r\n")
                       'utf-8)))
                ;; Both header-bytes and body are unibyte — concat is safe.
                (concat header-bytes body))
            (setq url-http-data saved-data)))
      ;; No body, or host not allow-listed — just call original
      (funcall orig-fn))))

(defun ecard-sync--allowed-hosts-for-server ()
  "Return the list of hosts the multibyte fix is permitted to rewrite.
Derived from `ecard-sync-server' so that the advice acts only on the
CardDAV endpoint the user has configured.  Returns nil when the
server is not yet configured (caller is presumably running a unit
test or the configuration hasn't been loaded), in which case the
advice falls back to its previous unconditional behavior — but only
inside `ecard-sync--with-url-fix', so the global blast radius is
still gone."
  (let ((server ecard-sync-server))
    (cond
     ((null server) nil)
     ((ecard-carddav-server-p server)
      (let ((url (oref server url)))
        (when (stringp url)
          (let ((host (condition-case nil
                          (url-host (url-generic-parse-url url))
                        (error nil))))
            (when host (list host))))))
     ((listp server)
      (let ((url (plist-get server :url)))
        (when (stringp url)
          (let ((host (condition-case nil
                          (url-host (url-generic-parse-url url))
                        (error nil))))
            (when host (list host)))))))))

(defmacro ecard-sync--with-url-fix (&rest body)
  "Run BODY with the multibyte-request fix advice installed.
The advice is added before BODY runs and removed unconditionally
after, so an unwind from inside BODY (signal, `quit', non-local
exit) does not leave the advice attached to `url-http-create-request'
where it would interpose on every other url.el caller in the
session (gnus, eww, package.el, gptel, mu4e, auth-source).

The advice is also gated on the configured CardDAV server's host
via `ecard-sync--allowed-hosts' so any unrelated `url-retrieve'
that happens to fire concurrently (a hook in `pre-command-hook',
a Org export, an idle timer) is left alone."
  (declare (indent 0) (debug t))
  `(let ((ecard-sync--allowed-hosts (ecard-sync--allowed-hosts-for-server)))
     (unwind-protect
         (progn
           (advice-add 'url-http-create-request :around
                       #'ecard-sync--fix-multibyte-request)
           ,@body)
       (advice-remove 'url-http-create-request
                      #'ecard-sync--fix-multibyte-request))))

;;; Custom group

(defgroup ecard-sync nil
  "Sync org-contacts with CardDAV using ecard-carddav."
  :group 'ecard
  :prefix "ecard-sync-")

;;; Customization variables

(defcustom ecard-sync-server nil
  "CardDAV server to sync with.
Should be an element from `ecard-carddav-servers' or an
`ecard-carddav-server' object."
  :type '(choice (const :tag "Not configured" nil)
                 (sexp :tag "Server configuration"))
  :group 'ecard-sync)

(defcustom ecard-sync-addressbook-name nil
  "Name of addressbook to sync with on the server.
If nil, uses the first addressbook found."
  :type '(choice (const :tag "First available" nil)
                 (string :tag "Addressbook name"))
  :group 'ecard-sync)

(defcustom ecard-sync-prefer-local t
  "When non-nil, prefer local (org) values during merge.
When nil, prefer server values."
  :type 'boolean
  :group 'ecard-sync)

;;; Internal variables

(defvar ecard-sync--debug nil
  "When non-nil, print debug messages during sync.")

(defvar ecard-sync--addressbook-cache nil
  "Cached addressbook object to avoid repeated discovery.")

(defvar ecard-sync--resource-cache nil
  "Cached list of (resource . ecard) for the current addressbook.
Populated on first use by a single multiget request.")

;;; Utility functions

(defun ecard-sync--debug (format-string &rest args)
  "Print debug message if `ecard-sync--debug' is non-nil.
FORMAT-STRING and ARGS are passed to `message'."
  (when ecard-sync--debug
    (apply #'message (concat "[ecard-sync] " format-string) args)))

(defun ecard-sync--get-server ()
  "Get the configured server object.
Normalizes plist configs to server objects."
  (unless ecard-sync-server
    (user-error "ecard-sync-server not configured"))
  (let ((server ecard-sync-server))
    ;; Normalize plist to server object if needed
    (if (ecard-carddav-server-p server)
        server
      ;; Convert plist to server object
      (ecard-carddav-server-create
       :url (plist-get server :url)
       :auth (ecard-carddav-auth-basic-create
              :username (plist-get server :username)
              :password (plist-get server :password))))))

(defun ecard-sync--get-addressbook ()
  "Get the addressbook to sync with.
Discovers addressbooks if needed and caches the result."
  (unless ecard-sync--addressbook-cache
    (let* ((server (ecard-sync--get-server))
           (addressbooks (ecard-carddav-discover-addressbooks server)))
      (unless addressbooks
        (user-error "No addressbooks found on server"))
      (setq ecard-sync--addressbook-cache
            (if ecard-sync-addressbook-name
                (or (cl-find ecard-sync-addressbook-name addressbooks
                             :key (lambda (ab) (oref ab display-name))
                             :test #'string=)
                    (user-error "Addressbook '%s' not found" ecard-sync-addressbook-name))
              (car addressbooks)))))
  ecard-sync--addressbook-cache)

(defun ecard-sync-clear-cache ()
  "Clear the addressbook and resource caches.
Call this if server configuration changes."
  (interactive)
  (setq ecard-sync--addressbook-cache nil
        ecard-sync--resource-cache nil)
  (message "ecard-sync cache cleared"))

(defun ecard-sync--split-name (full-name)
  "Split FULL-NAME into structured name components.
Returns list (family given additional prefix suffix).
Handles \"Firstname Lastname\" and \"Firstname Middlename Lastname\"."
  (let ((parts (split-string (string-trim full-name) "\\s-+" t)))
    (cond
     ;; Single name
     ((= (length parts) 1)
      (list "" (car parts) "" "" ""))
     ;; Two names: Given Family
     ((= (length parts) 2)
      (list (cadr parts) (car parts) "" "" ""))
     ;; Three or more names: Given Additional Family
     (t
      (list (car (last parts))
            (car parts)
            (mapconcat #'identity (butlast (cdr parts)) " ")
            ""
            "")))))

(defun ecard-sync--clean-string (str)
  "Strip invisible Unicode control characters from STR.
Removes bidirectional controls (U+200E-200F, U+202A-202E,
U+2066-2069), zero-width characters (U+200B-200D, U+FEFF),
and other non-printing formatting characters that commonly
appear from copy-paste."
  (when str
    (replace-regexp-in-string
     "[\x200b-\x200f\x202a-\x202e\x2060-\x2069\xfeff\xad]"
     "" str)))

(defun ecard-sync--parse-location (location-str)
  "Parse LOCATION-STR (lat,lon) into geo URI format.
Returns string like \"geo:37.386,-122.082\" or nil."
  (when (and location-str (string-match "^\\([0-9.-]+\\),\\([0-9.-]+\\)$" location-str))
    (format "geo:%s,%s" (match-string 1 location-str) (match-string 2 location-str))))

(defun ecard-sync--format-location (geo-uri)
  "Format GEO-URI into lat,lon string.
Returns string like \"37.386,-122.082\" or nil."
  (when (and geo-uri (string-match "^geo:\\([0-9.-]+\\),\\([0-9.-]+\\)" geo-uri))
    (format "%s,%s" (match-string 1 geo-uri) (match-string 2 geo-uri))))

(defun ecard-sync--parse-rev-timestamp (rev-string)
  "Parse vCard REV timestamp to Emacs time.
REV-STRING should be in ISO 8601 basic format: YYYYMMDDTHHMMSSZ.
Returns Emacs time value or nil if parsing fails."
  (when (and rev-string
             (string-match
              "^\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)T\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)Z$"
              rev-string))
    (encode-time
     (string-to-number (match-string 6 rev-string))
     (string-to-number (match-string 5 rev-string))
     (string-to-number (match-string 4 rev-string))
     (string-to-number (match-string 3 rev-string))
     (string-to-number (match-string 2 rev-string))
     (string-to-number (match-string 1 rev-string))
     t)))

(defun ecard-sync--parse-org-timestamp (timestamp-string)
  "Parse Org-mode timestamp to Emacs time.
TIMESTAMP-STRING should be like \"[2025-01-28 Tue 12:00]\".
Returns Emacs time value or nil if parsing fails."
  (when (and timestamp-string (not (string-empty-p timestamp-string)))
    (condition-case nil
        (let ((decoded (org-parse-time-string timestamp-string)))
          (apply #'encode-time decoded))
      (error nil))))

(defun ecard-sync--empty-value-p (value)
  "Return non-nil if VALUE is semantically empty.
VALUE is considered empty if it is:
- nil
- empty string
- whitespace-only string
- a list where ALL elements are nil or empty/blank strings."
  (cond
   ((null value) t)
   ((stringp value) (string-blank-p value))
   ((listp value)
    (cl-every (lambda (elem)
                (or (null elem)
                    (and (stringp elem) (string-blank-p elem))))
              value))
   (t nil)))

(defun ecard-sync--slot-empty-p (prop-list)
  "Return non-nil if PROP-LIST is semantically empty.
PROP-LIST should be a list of ecard-property objects.
Returns t if the list is nil or if all property values are empty."
  (or (null prop-list)
      (cl-every (lambda (prop)
                  (ecard-sync--empty-value-p (ecard-property-value prop)))
                prop-list)))

;;; Org-to-ecard conversion

;;;###autoload
(defun ecard-sync-org-to-ecard ()
  "Convert current org headline to ecard object.
Returns a new ecard object with properties extracted from org entry."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))

  (save-excursion
    (org-back-to-heading t)
    (let* ((element (org-element-at-point))
           (headline (org-element-property :raw-value element))
           (tags (org-element-property :tags element))
           (fn (string-trim headline))
           (n (ecard-sync--split-name fn))
           (props (org-entry-properties))
           (email (ecard-sync--clean-string (cdr (assoc "EMAIL" props))))
           (email2 (ecard-sync--clean-string (cdr (assoc "EMAIL2" props))))
           (phone (ecard-sync--clean-string (cdr (assoc "PHONE" props))))
           (address (ecard-sync--clean-string (cdr (assoc "ADDRESS" props))))
           (org-name (ecard-sync--clean-string (cdr (assoc "ORG" props))))
           (note (ecard-sync--clean-string
                  (save-excursion
                    (let ((body-end (org-entry-end-position)))
                      (org-end-of-meta-data t)
                      (let ((text (string-trim
                                   (buffer-substring-no-properties
                                    (point) body-end))))
                        (unless (string-empty-p text) text))))))
           (birthday (ecard-sync--clean-string (cdr (assoc "BIRTHDAY" props))))
           (location (ecard-sync--clean-string (cdr (assoc "LOCATION" props))))
           (org-id (cdr (assoc "ID" props)))
           (vc (ecard-create :fn fn :n n)))

      ;; Add email(s)
      (when (and email (not (string-empty-p email)))
        (ecard-set-property vc 'email email))
      (when (and email2 (not (string-empty-p email2)))
        (ecard-add-property vc 'email email2))

      ;; Add phone
      (when (and phone (not (string-empty-p phone)))
        (ecard-set-property vc 'tel phone))

      ;; Add address (parse as structured if contains semicolons)
      (when (and address (not (string-empty-p address)))
        (let ((adr-components (if (string-match-p ";" address)
                                  (split-string address ";")
                                (list "" "" address "" "" "" ""))))
          (ecard-set-property vc 'adr adr-components)))

      ;; Add organization
      (when (and org-name (not (string-empty-p org-name)))
        (ecard-set-property vc 'org (list org-name)))

      ;; Add note
      (when (and note (not (string-empty-p note)))
        (ecard-set-property vc 'note note))

      ;; Add birthday
      (when (and birthday (not (string-empty-p birthday)))
        (ecard-set-property vc 'bday birthday))

      ;; Add location as GEO
      (when (and location (not (string-empty-p location)))
        (let ((geo-uri (ecard-sync--parse-location location)))
          (when geo-uri
            (ecard-set-property vc 'geo geo-uri))))

      ;; Add tags as categories
      (when tags
        (ecard-set-property vc 'categories tags))

      ;; Use org ID as vCard UID
      (when (and org-id (not (string-empty-p org-id)))
        (ecard-set-property vc 'uid org-id))

      ;; H-SYNC-2: do NOT stamp a REV here.  REV must reflect the last
      ;; time the vCard's *payload* changed, not the last time we ran
      ;; the converter.  Stamping REV unconditionally meant every sync
      ;; pass looked like a fresh edit to other CardDAV clients, which
      ;; broke their conflict detection (their merge code thinks our
      ;; trivially-converted-but-unchanged vCard is the latest writer).
      ;; The bump happens in `ecard-sync--stamp-rev-if-changed' once we
      ;; can compare the merged result against the server's cached vCard.
      vc)))

;;; Ecard-to-org update

;;;###autoload
(defun ecard-sync-ecard-to-org (vc &optional update-id)
  "Update current org headline from ecard object VC.
If UPDATE-ID is non-nil, also update the org :ID property from the vCard UID."
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  (unless (ecard-p vc)
    (user-error "Argument must be an ecard object"))

  (save-excursion
    (org-back-to-heading t)

    (let ((uid (ecard-get-property-value vc 'uid))
          (emails (ecard-get-property-values vc 'email))
          (tel (ecard-get-property-value vc 'tel))
          (adr (ecard-get-property-value vc 'adr))
          (org-name (ecard-get-property-value vc 'org))
          (note (ecard-get-property-value vc 'note))
          (bday (ecard-get-property-value vc 'bday))
          (geo (ecard-get-property-value vc 'geo))
          (categories (ecard-get-property-value vc 'categories)))

      ;; Update org ID if requested (when adopting server's UID)
      (when (and update-id uid)
        (org-set-property "ID" uid))

      ;; Set EMAIL and EMAIL2
      (when emails
        (let ((email1 (car emails))
              (email2 (cadr emails)))
          (when (and email1 (not (string-blank-p email1)))
            (org-set-property "EMAIL" email1))
          (when (and email2 (not (string-blank-p email2)))
            (org-set-property "EMAIL2" email2))))

      ;; Set PHONE
      (when (and tel (not (string-blank-p tel)))
        (org-set-property "PHONE" tel))

      ;; Set ADDRESS
      (when adr
        (let ((adr-str (if (listp adr)
                           (mapconcat #'identity adr ";")
                         adr)))
          (when (not (string-blank-p adr-str))
            (org-set-property "ADDRESS" adr-str))))

      ;; Set ORG
      (when org-name
        (let ((org-str (if (listp org-name)
                           (car org-name)
                         org-name)))
          (when (and org-str (not (string-blank-p org-str)))
            (org-set-property "ORG" org-str))))

      ;; Set body text from NOTE
      (when (and note (not (string-blank-p note)))
        ;; Remove legacy :NOTE: property if present
        (org-back-to-heading t)
        (when (org-entry-get (point) "NOTE")
          (org-delete-property "NOTE"))
        ;; Replace body text
        (org-back-to-heading t)
        (let ((body-end (org-entry-end-position)))
          (org-end-of-meta-data t)
          (delete-region (point) body-end)
          (insert note "\n")))

      ;; Set BIRTHDAY
      (when (and bday (not (string-blank-p bday)))
        (org-set-property "BIRTHDAY" bday))

      ;; Set LOCATION from GEO
      (when geo
        (let ((location (ecard-sync--format-location geo)))
          (when (and location (not (string-blank-p location)))
            (org-set-property "LOCATION" location))))

      ;; Set tags from CATEGORIES
      (when (and categories (listp categories))
        (org-set-tags categories)))))

;;; Server operations

(defun ecard-sync--ensure-resources (addressbook)
  "Ensure all resources are fetched and cached for ADDRESSBOOK.
Uses a single multiget request to fetch all vCards at once."
  (unless ecard-sync--resource-cache
    (ecard-sync--debug "Fetching all resources via multiget...")
    (let ((resources (ecard-carddav-list-resources addressbook)))
      (if (null resources)
          (setq ecard-sync--resource-cache 'empty)
        (let* ((paths (mapcar (lambda (r) (oref r path)) resources))
               (fetched (ecard-carddav-multiget-resources addressbook paths)))
          (setq ecard-sync--resource-cache
                (mapcar (lambda (r) (cons r (oref r ecard))) fetched))))))
  (if (eq ecard-sync--resource-cache 'empty)
      nil
    ecard-sync--resource-cache))

(defun ecard-sync--find-resource-by-uid (addressbook uid)
  "Find resource in ADDRESSBOOK whose vCard's UID property equals UID.
Returns the (resource . ecard) cons cell or nil.

Path-based lookup is unreliable: CardDAV servers (Radicale, SOGo, Google)
routinely synthesize resource filenames from internal IDs that have no
relationship to the vCard's UID, so a path suffix match is at best
coincidental and at worst silently merges the wrong vCard into a local
contact (RFC 6350 §6.7.6, RFC 6352 §3)."
  (let ((entries (ecard-sync--ensure-resources addressbook)))
    (cl-find-if (lambda (entry)
                  (let ((vc-uid (ecard-get-property-value (cdr entry) 'uid)))
                    (and vc-uid (string= vc-uid uid))))
                entries)))

(defun ecard-sync--find-resource-by-fn (addressbook fn)
  "Find resource in ADDRESSBOOK with matching formatted name FN.
Returns cons (resource . ecard) or nil.
If multiple matches exist, prompts the user to choose."
  (ecard-sync--debug "Searching for FN=%s" fn)
  (let* ((entries (ecard-sync--ensure-resources addressbook))
         (matches (cl-remove-if-not
                   (lambda (entry)
                     (let* ((vc (cdr entry))
                            (server-fn (ecard-get-property-value vc 'fn)))
                       (and server-fn
                            (string= (downcase server-fn) (downcase fn)))))
                   entries)))
    (cond
     ((null matches) nil)
     ((= (length matches) 1) (car matches))
     (t
      ;; Multiple matches: let user pick
      (let* ((choices
              (mapcar (lambda (entry)
                        (let* ((r (car entry))
                               (vc (cdr entry))
                               (uid (or (ecard-get-property-value vc 'uid) "?"))
                               (email (or (ecard-get-property-value vc 'email) ""))
                               (path (oref r path)))
                          (cons (format "%s  UID:%s  %s" path uid email)
                                entry)))
                      matches))
             (choice (completing-read
                      (format "Multiple vCards for \"%s\" — choose: " fn)
                      (mapcar #'car choices) nil t)))
        (cdr (assoc choice choices)))))))

;;; Merge logic

(defun ecard-sync--determine-prefer-local (synced-string rev-string)
  "Determine effective merge direction from timestamps.
SYNCED-STRING is the Org SYNCED property value (or nil).
REV-STRING is the server vCard REV value (or nil).

Returns the effective value for `ecard-sync-prefer-local':
- No REV at all: defer to `ecard-sync-prefer-local' (the server didn't
  give us a clock to compare against, so we cannot do better than the
  user's configured policy).
- REV present but no SYNCED (the FIRST CONTACT case, H-SYNC-3): return
  nil (prefer server).  The original implementation fell back to the
  configured `ecard-sync-prefer-local', whose default of t silently
  destroyed server data on the very first sync of a stub headline
  whose only attribute was the contact's name -- exactly the case
  where the server is authoritative and the local entry is just a
  placeholder.  Users with rich Google/Fastmail data and a small org
  outline lost their entire address book the first time they ran
  `M-x ecard-sync-entry'.
- REV newer than SYNCED: return nil (prefer server — it changed since
  we last synced).
- REV older than or equal to SYNCED: return t (prefer local — server
  unchanged since last sync, so local edits take priority)."
  (let ((synced-time (ecard-sync--parse-org-timestamp synced-string))
        (rev-time (ecard-sync--parse-rev-timestamp rev-string)))
    (cond
     ;; No server REV at all: caller's configured policy.
     ((null rev-time)
      ecard-sync-prefer-local)
     ;; REV present but SYNCED missing: first contact -> server wins.
     ((null synced-time)
      nil)
     ;; REV newer than SYNCED: server changed since last sync.
     ((time-less-p synced-time rev-time)
      nil)
     ;; REV older than or equal to SYNCED: server unchanged.
     (t t))))

(defun ecard-sync--ecards-equivalent-p (a b)
  "Return non-nil when ecards A and B carry the same payload.
Compares every mapped property and the extended-property alist
ignoring the REV timestamp.  Property values are normalized via
`ecard-sync--empty-value-p' so that nil, the empty string, and a
list of all-blank components all compare equal -- without that, an
EMAIL slot holding (\"\") and a slot holding nil would tell us the
merge produced a change when no real change took place.

Used by H-SYNC-2 to decide whether to stamp a fresh REV on the
merged vCard.  The original code re-stamped on every sync and so
made REV useless as a conflict-detection signal: every other client
saw an apparently-fresh write from us and mis-classified itself as
the older writer in its own merge logic."
  (and (ecard-p a) (ecard-p b)
       (cl-every
        (lambda (slot)
          (let ((va (ecard--slot-value a slot))
                (vb (ecard--slot-value b slot)))
            (cond
             ((and (ecard-sync--slot-empty-p va)
                   (ecard-sync--slot-empty-p vb))
              t)
             (t
              (equal (ecard-sync--slot-value-canonical va)
                     (ecard-sync--slot-value-canonical vb))))))
        '(fn n email tel adr org note bday geo categories uid))
       (equal (ecard-sync--extended-canonical (ecard-extended a))
              (ecard-sync--extended-canonical (ecard-extended b)))))

(defun ecard-sync--slot-value-canonical (props)
  "Return canonical form of a slot's PROPS list for `equal' comparison.
PROPS is a list of `ecard-property' objects.  We extract just the
value of each (parameters and group are intentionally not part of
the equivalence check, since a server may add a TYPE=internet that
the local representation lacks without that constituting a real
content change), and sort string lists so that order does not
matter."
  (let ((values (mapcar #'ecard-property-value props)))
    (if (cl-every #'stringp values)
        (sort (copy-sequence values) #'string<)
      values)))

(defun ecard-sync--extended-canonical (extended)
  "Return canonical form of EXTENDED alist for `equal' comparison.
Sorts the alist by key so that the order in which X-FOO and X-BAR
appear does not affect equivalence."
  (when extended
    (sort (mapcar (lambda (entry)
                    (cons (car entry)
                          (mapcar #'ecard-property-value (cdr entry))))
                  extended)
          (lambda (a b)
            (string< (format "%s" (car a)) (format "%s" (car b)))))))

(defun ecard-sync--merge-ecards (local-vc server-vc)
  "Merge LOCAL-VC and SERVER-VC.
Returns new ecard object with merged properties.

When `ecard-sync-prefer-local' is non-nil, local is authoritative:
its non-empty values win on every mapped slot, and only when the
local side is empty do we fall through to the server's value (this
is the H-SYNC-4 fix: the original code threw the server value away
unconditionally, so an EMAIL on the server with a blank :EMAIL
property in org silently lost the server email on the first sync).

When `ecard-sync-prefer-local' is nil, the same logic runs with the
sides reversed: the server is authoritative but a server-blank slot
falls through to the local value rather than being deleted.

Extended properties (X-* slots) follow the same fall-through rule:
if the preferred side has none, the other side's are used.

The merged vCard's REV is left as the SERVER's REV here.  The caller
(`ecard-sync--do-entry') compares the merged vCard against the server's
cached form and stamps a fresh REV only when the merge actually changed
something — see H-SYNC-2.  This keeps REV meaningful as a content
fingerprint rather than a sync-event timestamp."
  (let ((merged (ecard)))

    ;; Set VERSION:4.0
    (setf (ecard-version merged)
          (list (ecard-property :name "VERSION" :value "4.0")))

    ;; H-SYNC-4: the preferred side wins when non-empty; otherwise we
    ;; fall through to the other side instead of dropping the value.
    ;; The semantics intentionally diverge from the prior "preferred
    ;; side is authoritative including its emptiness" rule, because
    ;; that rule destroyed user data whenever the local headline had
    ;; not yet had its EMAIL/TEL/etc. filled in.
    (dolist (slot '(fn n email tel adr org note bday geo categories uid))
      (let* ((local-val (ecard--slot-value local-vc slot))
             (server-val (ecard--slot-value server-vc slot))
             (local-normalized
              (if (ecard-sync--slot-empty-p local-val) nil local-val))
             (server-normalized
              (if (ecard-sync--slot-empty-p server-val) nil server-val))
             (value (if ecard-sync-prefer-local
                        (or local-normalized server-normalized)
                      (or server-normalized local-normalized))))
        (when value
          (ecard--set-slot-value merged slot value))))

    ;; Extended (X-*) properties: same fall-through rule.
    (let ((local-ext (ecard-extended local-vc))
          (server-ext (ecard-extended server-vc)))
      (setf (ecard-extended merged)
            (if ecard-sync-prefer-local
                (or local-ext server-ext)
              (or server-ext local-ext))))

    ;; Carry the server's REV through unchanged.  The caller decides
    ;; whether to bump it based on whether the merge actually changed
    ;; the payload (H-SYNC-2).  Falling back to the local REV when the
    ;; server has none keeps a brand-new local-only vCard from losing
    ;; its REV slot entirely.
    (let ((rev-source-prop
           (or (car (ecard--slot-value server-vc 'rev))
               (car (ecard--slot-value local-vc 'rev)))))
      (when rev-source-prop
        (ecard-set-property merged 'rev
                            (ecard-property-value rev-source-prop))))

    merged))

(defun ecard-sync--stamp-rev-if-changed (merged-vc server-vc)
  "Set REV on MERGED-VC only when its payload differs from SERVER-VC.
Returns MERGED-VC.

H-SYNC-2: stamping a fresh REV on every sync turned the timestamp
into noise.  Other CardDAV clients use REV as the deciding signal in
their own merge logic; if our writes always look fresher than
theirs, ours always win even when we contributed no real change.

The comparison ignores REV (obviously) and treats nil / empty-string
/ all-blank-list values as equivalent.  See
`ecard-sync--ecards-equivalent-p'."
  (unless (ecard-sync--ecards-equivalent-p merged-vc server-vc)
    (ecard-set-property merged-vc 'rev
                        (format-time-string "%Y%m%dT%H%M%SZ" nil t)))
  merged-vc)

(defun ecard-sync--replace-cached-resource (old-resource new-resource)
  "Replace OLD-RESOURCE in `ecard-sync--resource-cache' with NEW-RESOURCE.
NEW-RESOURCE carries the fresh ETag returned by the just-completed PUT.
If OLD-RESOURCE is nil (a freshly-created vCard), NEW-RESOURCE is appended.
Without this, subsequent iterations of `ecard-sync-all-entries' would see
the pre-upload snapshot and either issue stale-ETag PUTs (412) or compare
against pre-PUT data, costing idempotency."
  (when (consp ecard-sync--resource-cache)
    (let ((new-entry (cons new-resource (oref new-resource ecard))))
      (if (null old-resource)
          (setq ecard-sync--resource-cache
                (append ecard-sync--resource-cache (list new-entry)))
        (setq ecard-sync--resource-cache
              (mapcar (lambda (entry)
                        (if (eq (car entry) old-resource)
                            new-entry
                          entry))
                      ecard-sync--resource-cache))))))

;;; Sync command

;;;###autoload
(defun ecard-sync-entry ()
  "Synchronize current org-contacts entry with CardDAV server.
Process:
1. Check if org :ID exists on server
2. If found on server: merge bidirectionally
3. If not found: search by FN (formatted name)
   - If found by FN: adopt server's UID (change org :ID to match)
   - If not found: use org :ID to create new vCard on server
4. Upload merged vCard to server

The org :ID property is used directly as the vCard UID.
If a vCard is found on the server by name search, the org :ID
is changed to match the server's UID.

The url.el multibyte-request fix is installed only for the duration
of this call, scoped to the configured CardDAV host (H-SYNC-1).  When
batching syncs through `ecard-sync-all-entries', that loop installs
the advice once around the whole batch and dispatches to the internal
`ecard-sync--do-entry' worker so we don't pay the advice-add/remove
cost per heading."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  (ecard-sync--with-url-fix
   (ecard-sync--do-entry)))

(defcustom ecard-sync-confirm-id-rewrite t
  "When non-nil, prompt before adopting a server UID over the org `:ID:'.
H-SYNC-7: when an org headline's `:ID:' lookup misses on the server
and an FN-only search finds a match, the original implementation
silently overwrote the local `:ID:' with the server's UID.  org-roam
links, archive references, and any external system that addressed
the heading by its old ID broke without warning.  When this option
is non-nil (the default), the user is asked before the rewrite, and
the old ID is preserved in the new `:OLD_ID:' property so it can be
recovered if external links break.

Set to nil to restore the silent overwrite behavior, e.g. for a
fresh import where the IDs were never referenced anywhere external."
  :type 'boolean
  :group 'ecard-sync)

(defun ecard-sync--ask-id-rewrite (old-id new-id local-fn)
  "Prompt the user before replacing OLD-ID with NEW-ID for LOCAL-FN.
Returns non-nil when the rewrite is approved.  When
`ecard-sync-confirm-id-rewrite' is nil the rewrite is approved
without prompting (the legacy behavior).  Otherwise the user sees a
yes-or-no question naming the contact, the old ID, and the proposed
new ID.

H-SYNC-7: a UID rewrite is destructive to anything that addressed
the heading externally; require explicit consent."
  (or (not ecard-sync-confirm-id-rewrite)
      (yes-or-no-p
       (format "Adopt server UID %s for \"%s\" (replaces old :ID: %s)? "
               new-id local-fn old-id))))

(defun ecard-sync--do-entry ()
  "Internal worker for `ecard-sync-entry'.
Performs the same work but assumes the multibyte-request advice has
already been installed by the caller (via `ecard-sync--with-url-fix').

H-SYNC-8: buffer mutations are deferred until AFTER the server PUT
succeeds.  The original implementation set the org `:ID:'
property, called `ecard-sync-ecard-to-org', and stamped `:SYNCED:'
*before* checking whether the PUT failed -- so a 412/4xx/5xx left
the headline marked as if the sync had succeeded, and the next sync
compared a stale local REV against a newer-looking SYNCED stamp,
flipped to `prefer-local', and re-overwrote the server with the
local stub.  Failures now leave the org buffer untouched."
  (save-excursion
    (org-back-to-heading t)
    (let* ((addressbook (ecard-sync--get-addressbook))
           (local-vc (ecard-sync-org-to-ecard))
           (local-fn (ecard-get-property-value local-vc 'fn))
           (org-id (org-entry-get (point) "ID"))
           (synced-string (org-entry-get (point) "SYNCED"))
           (server-vc nil)
           (server-resource nil)
           (uid nil)
           (update-org-id nil)
           (preserve-old-id nil)
           (action nil))

      (cond
       ;; Case 1: Has org ID - try to find on server by ID
       ((and org-id (not (string-empty-p org-id)))
        (setq uid org-id)
        (let ((match (ecard-sync--find-resource-by-uid addressbook uid)))
          (if match
              (progn
                (setq server-resource (car match))
                (setq server-vc (cdr match))
                (setq action "merged with server"))
            ;; Not found by ID - search by FN.  H-SYNC-7: a single FN
            ;; match adopts the server's UID and rewrites our :ID: --
            ;; that is destructive to any external reference (org-roam,
            ;; archive links, ...) and must require explicit consent.
            (let ((match (ecard-sync--find-resource-by-fn addressbook local-fn)))
              (if match
                  (let* ((cand-vc (cdr match))
                         (cand-uid (ecard-get-property-value cand-vc 'uid)))
                    (if (ecard-sync--ask-id-rewrite org-id cand-uid local-fn)
                        (progn
                          (setq server-resource (car match))
                          (setq server-vc cand-vc)
                          (setq uid cand-uid)
                          (setq update-org-id t)
                          (setq preserve-old-id org-id)
                          (setq action
                                (format
                                 "found on server by name, adopted server UID (preserved :OLD_ID: %s)"
                                 org-id)))
                      ;; User declined: fall back to creating a new
                      ;; vCard under the local :ID:.  This is the
                      ;; safer default if the heading turns out to
                      ;; be a homonym.
                      (setq action
                            "user declined UID rewrite, creating new vCard with org :ID:")))
                (setq action "created on server with org ID"))))))

       ;; Case 2: No org ID - search by FN or generate new
       (t
        (let ((match (ecard-sync--find-resource-by-fn addressbook local-fn)))
          (if match
              (progn
                (setq server-resource (car match))
                (setq server-vc (cdr match))
                (setq uid (ecard-get-property-value server-vc 'uid))
                (setq update-org-id t)
                (setq action "found on server by name, adopted server UID"))
            (progn
              (setq uid (org-id-uuid))
              (setq update-org-id t)
              (setq action "created new vCard with generated UID"))))))

      ;; Determine merge direction from timestamps.
      (let* ((server-rev (when server-vc
                           (ecard-get-property-value server-vc 'rev)))
             (ecard-sync-prefer-local
              (ecard-sync--determine-prefer-local synced-string server-rev))
             (final-vc (if server-vc
                           (ecard-sync--merge-ecards local-vc server-vc)
                         local-vc)))

        ;; H-SYNC-2: stamp a fresh REV only when the merged vCard
        ;; differs from the server's cached vCard.  If we are creating
        ;; a brand-new contact (no `server-vc'), there is nothing to
        ;; compare against and a REV is still required by RFC 6350.
        (if server-vc
            (ecard-sync--stamp-rev-if-changed final-vc server-vc)
          (unless (ecard-get-property-value final-vc 'rev)
            (ecard-set-property
             final-vc 'rev
             (format-time-string "%Y%m%dT%H%M%SZ" nil t))))

        ;; Ensure UID is set
        (ecard-set-property final-vc 'uid uid)

        ;; H-SYNC-8: PUT BEFORE any buffer mutation.  Capture the new
        ;; resource (which carries the server-rewritten ETag and may
        ;; carry a server-rewritten UID) and only then write back to
        ;; the org buffer.  The `let*' binding is intentionally
        ;; sequential so a failure in `ecard-carddav-put-ecard' raises
        ;; before we touch a single org property.
        (let* ((path (if server-resource
                         (oref server-resource url)
                       (concat (url-hexify-string uid) ".vcf")))
               (le (if server-resource
                       (oref server-resource line-endings)
                     'crlf))
               (etag (and server-resource (oref server-resource etag)))
               (new-resource
                (ecard-carddav-put-ecard addressbook path final-vc etag le))
               (server-uid-after-put
                (and (ecard-carddav-resource-p new-resource)
                     (let ((vc (oref new-resource ecard)))
                       (and vc (ecard-get-property-value vc 'uid)))))
               ;; If the server normalized the UID on PUT (e.g. added
               ;; a `urn:uuid:' prefix or changed casing), the org
               ;; entry must adopt that normalized form rather than
               ;; the value we sent up; otherwise the next sync's
               ;; UID-based lookup would miss.
               (final-uid (or server-uid-after-put uid))
               ;; Server's REV from the PUT response is what other
               ;; clients will compare against.  Prefer it over our
               ;; locally-stamped value when present so that mirroring
               ;; clients see a consistent fingerprint.
               (final-rev (or (and (ecard-carddav-resource-p new-resource)
                                   (let ((vc (oref new-resource ecard)))
                                     (and vc
                                          (ecard-get-property-value vc 'rev))))
                              (ecard-get-property-value final-vc 'rev))))
          (ecard-sync--replace-cached-resource server-resource new-resource)

          ;; PUT succeeded; now safe to mutate the buffer.  If anything
          ;; in this block signals, the local file's SYNCED stamp will
          ;; not advance, which is the conservative choice.
          (when preserve-old-id
            (org-set-property "OLD_ID" preserve-old-id))
          (when update-org-id
            (org-set-property "ID" final-uid))
          ;; Reflect any server-side normalization back into the
          ;; merged vCard so `ecard-sync-ecard-to-org' writes the
          ;; canonical UID/REV the server returned.
          (when (and final-uid
                     (not (equal final-uid
                                 (ecard-get-property-value final-vc 'uid))))
            (ecard-set-property final-vc 'uid final-uid))
          (when (and final-rev
                     (not (equal final-rev
                                 (ecard-get-property-value final-vc 'rev))))
            (ecard-set-property final-vc 'rev final-rev))
          (ecard-sync-ecard-to-org final-vc)

          (org-back-to-heading t)
          (org-set-property "SYNCED"
                            (format-time-string "[%Y-%m-%d %a %H:%M]"))

          (message "Synced \"%s\": %s" local-fn action))))))

(defcustom ecard-sync-error-budget 10
  "Number of consecutive errors that abort `ecard-sync-all-entries'.
Stops a runaway sync when the server is returning auth or transport
failures uniformly, instead of hammering it once per heading."
  :type 'integer
  :group 'ecard-sync)

(defcustom ecard-sync-entry-tag "CONTACT"
  "Org tag that marks a heading as a contact for `ecard-sync-all-entries'.
When non-nil, only headings carrying this tag (or one of the property
names listed in `ecard-sync-entry-properties', or matching
`ecard-sync-entry-predicate' if non-nil) are synced.

H-SYNC-5: the original implementation called `org-map-entries' with no
predicate, so every heading in the buffer was treated as a contact.
A `* Notes' or `* Meeting agenda' heading nested inside the contact
tree would be uploaded as a vCard whose FN was the literal text
\"Notes\" -- in the worst case overwriting a real server contact named
\"Notes\".  Filtering by tag matches the org-contacts convention and
matches what most users intuitively expect.

Set to nil to disable tag-based filtering and rely on
`ecard-sync-entry-properties' / `ecard-sync-entry-predicate' alone."
  :type '(choice (const :tag "Disable tag filter" nil)
                 (string :tag "Tag name"))
  :group 'ecard-sync)

(defcustom ecard-sync-entry-properties '("EMAIL" "PHONE" "ADDRESS")
  "Org property names whose presence marks a heading as a contact.
A heading qualifies for `ecard-sync-all-entries' if it carries the
`ecard-sync-entry-tag' OR has at least one of these properties.  An
entry matched only by `ID' would not qualify, because nearly every
org-id-tracked heading has an ID -- requiring at least one
contact-shaped property avoids accidentally syncing every heading
that ever passed through `org-id-get-create'."
  :type '(repeat string)
  :group 'ecard-sync)

(defcustom ecard-sync-entry-predicate nil
  "Optional predicate to decide whether a heading should be synced.
Called with point on the heading; the heading is synced when the
predicate returns non-nil.

When nil (the default), the built-in tag/property filter is used; see
`ecard-sync-entry-tag' and `ecard-sync-entry-properties'.

A non-nil predicate REPLACES the built-in filter rather than
augmenting it, because the most common reason to install a custom
predicate is exactly to opt out of the defaults."
  :type '(choice (const :tag "Use built-in filter" nil)
                 function)
  :group 'ecard-sync)

(defun ecard-sync--entry-is-contact-p ()
  "Return non-nil when the heading at point should be synced as a contact.
Honors `ecard-sync-entry-predicate' if set; otherwise checks for
`ecard-sync-entry-tag' (case-sensitive, as Org tags are) or any of
`ecard-sync-entry-properties'.

Without this filter, `ecard-sync-all-entries' walks every heading in
the buffer and uploads each as a vCard (H-SYNC-5)."
  (cond
   ((functionp ecard-sync-entry-predicate)
    (funcall ecard-sync-entry-predicate))
   (t
    (or (and ecard-sync-entry-tag
             (member ecard-sync-entry-tag (org-get-tags nil t)))
        (cl-some (lambda (prop)
                   (let ((v (org-entry-get nil prop)))
                     (and v (not (string-empty-p (string-trim v))))))
                 ecard-sync-entry-properties)))))

(defvar ecard-sync--error-log-buffer-name "*ecard-sync errors*"
  "Name of the buffer where `ecard-sync-all-entries' logs failures.")

(defun ecard-sync--log-error (heading err)
  "Append a one-line summary of ERR (and HEADING) to the error log buffer.
Each call records both the message form and the underlying signal
data, because `error-message-string' on a structured signal like
`ecard-carddav-http-error' would otherwise lose the status code that
makes the failure actionable (H-SYNC-6)."
  (let ((buf (get-buffer-create ecard-sync--error-log-buffer-name)))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert (format "[%s] %s :: %s :: %S\n"
                      (format-time-string "%Y-%m-%d %H:%M:%S")
                      (or heading "<no heading>")
                      (or (and (consp err) (symbolp (car err)) (car err))
                          'error)
                      err)))))

(defun ecard-sync--abort-on-fatal-p (err)
  "Return non-nil when ERR represents a server condition we must NOT retry.
401 (auth failure), 403 (forbidden), and any 5xx response are
classified as fatal: the configuration is wrong or the server is
broken, and re-issuing the same request a thousand more times in
the loop will not change the answer.  Treating them as terminal
keeps the user from getting a wall of identical error lines and
spares the server an avoidable DoS-shaped request burst (H-SYNC-6)."
  (and (consp err)
       (eq (car err) 'ecard-carddav-http-error)
       (let ((data (cdr err)))
         (cl-some (lambda (item)
                    (and (integerp item)
                         (or (= item 401)
                             (= item 403)
                             (>= item 500))))
                  data))))

;;;###autoload
(defun ecard-sync-all-entries ()
  "Synchronize all org-contacts entries in current buffer.

Uses `org-map-entries' so that each call to `ecard-sync-entry' (which
rewrites the heading and inserts properties) does not interact with the
caller's iteration cursor.  Filters headings via
`ecard-sync--entry-is-contact-p' so we do not turn an unrelated
`* Meeting notes' heading into a vCard (H-SYNC-5).

Errors are routed through `ecard-sync--log-error' so the user can read
the full backtrace in `*ecard-sync errors*' instead of seeing only the
last `(message ...)' in the echo area, and the loop aborts immediately
on a fatal server condition (401, 403, 5xx) instead of issuing the
same broken request once per heading (H-SYNC-6)."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  ;; Install the multibyte-request fix once for the whole loop so we
  ;; pay the advice-add/remove cost a single time and so a `quit' from
  ;; the user mid-loop still tears it down via `unwind-protect'
  ;; (H-SYNC-1).
  (ecard-sync--with-url-fix
   (let ((count 0)
         (errors 0)
         (skipped 0)
         (consecutive-errors 0)
         (aborted nil))
     (save-excursion
       (org-map-entries
        (lambda ()
          (unless aborted
            (cond
             ;; H-SYNC-5: skip headings that don't look like a contact.
             ((not (ecard-sync--entry-is-contact-p))
              (setq skipped (1+ skipped)))
             (t
              (let ((heading (org-get-heading t t t t)))
                (condition-case err
                    (progn
                      (ecard-sync--do-entry)
                      (setq count (1+ count)
                            consecutive-errors 0))
                  ;; `quit' propagates cleanly so C-g actually
                  ;; interrupts mid-loop (H-SYNC-6).
                  (quit
                   (setq aborted 'quit)
                   (signal (car err) (cdr err)))
                  ;; Fatal server condition: log, mark aborted,
                  ;; stop walking.
                  (ecard-carddav-http-error
                   (setq errors (1+ errors))
                   (ecard-sync--log-error heading err)
                   (when (ecard-sync--abort-on-fatal-p err)
                     (setq aborted 'fatal)))
                  (error
                   (setq errors (1+ errors)
                         consecutive-errors (1+ consecutive-errors))
                   (ecard-sync--log-error heading err)
                   (when (>= consecutive-errors ecard-sync-error-budget)
                     (setq aborted 'budget)))))))))
        nil 'file))
     (cond
      ((eq aborted 'fatal)
       (message "Sync aborted on fatal server error (synced %d, errors %d, skipped %d).  See %s"
                count errors skipped ecard-sync--error-log-buffer-name))
      ((eq aborted 'budget)
       (message "Sync aborted after %d consecutive errors (synced %d, errors %d, skipped %d).  See %s"
                ecard-sync-error-budget count errors skipped
                ecard-sync--error-log-buffer-name))
      (t
       (if (zerop errors)
           (message "Synced %d entries (%d skipped)" count skipped)
         (message "Synced %d entries (%d errors, %d skipped).  See %s"
                  count errors skipped
                  ecard-sync--error-log-buffer-name)))))))

(provide 'ecard-sync)
;;; ecard-sync.el ends here
