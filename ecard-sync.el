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
;; - EMAIL: :EMAIL, :EMAIL2, :EMAIL3, ... properties
;; - TEL: :PHONE, :PHONE2, ... properties
;; - ADR: :ADDRESS, :ADDRESS2, ... properties (structured)
;;   A name with a type, such as :PHONE_WORK:, is read as well.
;; - ORG: :ORG property
;; - NOTE: entry body text (below property drawer)
;; - BDAY: :BIRTHDAY property
;; - GEO: :LOCATION property (lat,lon)
;; - CATEGORIES: org tags
;; - UID: org :ID property (unified identifier)
;;
;; Merging:
;; - No value that either side has is lost: e-mail addresses, phone
;;   numbers, addresses and tags are combined from both sides.
;; - The :SYNC_BASE: property records what both sides held at the last
;;   sync, so that a value deleted on one side is removed from the
;;   other instead of coming back.
;; - The server's card is edited line by line, never rewritten, so
;;   whatever the sync does not map stays as the server has it.
;;
;; Whole buffers:
;; - `ecard-sync-all-entries' syncs every contact of the buffer, and
;;   `ecard-sync-buffer' then adds the contacts only the server has.
;; - A heading is a contact when it has the tag CONTACT or a value for
;;   EMAIL, PHONE, ADDRESS (numbered and typed forms included), ID or
;;   SYNCED.  The tag NOSYNC leaves a heading out on purpose: it is
;;   no part of the sync, and is not reported.
;; - Every heading that is not synced gets a line in the buffer
;;   *ecard-sync errors*: where it is, why, and what to change.  Above
;;   those lines the buffer says at length what the sync did.
;; - The echo area gets a short line, such as
;;     1408 entries: U-1396 N-0/1 D-0/0 C-7/10 *errors*
;;   for the entries unchanged, new up/down, deleted up/down, and
;;   changed here/on the server.  F-3 tells of three failures, ABORTED
;;   of an early stop, and *errors* that the buffer has something.
;; - A contact deleted on one side is deleted on the other, after a
;;   question; see `ecard-sync-deletions'.  Deletions made here are
;;   known from a record in `ecard-sync-state-directory'.
;;
;; ID Synchronization:
;; - The org :ID property is used directly as the vCard UID
;; - If a vCard already exists on the server (found by FN search),
;;   the org entry's :ID is CHANGED to match the server's UID
;; - If creating a new vCard, the existing org :ID is used as the UID

;;; Code:

(require 'ecard)
(require 'ecard-carddav)
(require 'ecard-compat)
(require 'cl-lib)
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

;;; Value identity

(defun ecard-sync--component-string (component)
  "Return COMPONENT of a structured value as one string.
A component may itself be a list of sub-components."
  (cond
   ((null component) "")
   ((listp component) (mapconcat #'ecard-sync--component-string component ","))
   (t component)))

(defun ecard-sync--geo-text (value)
  "Return GEO VALUE as \"LAT,LON\", or nil if it is not a position.
VALUE is a geo URI, as vCard 4.0 has it, or the pair of vCard 3.0,
whose separator is a semicolon."
  (let ((text (string-trim (ecard-sync--component-string value))))
    (when (string-match
           "\\`\\(?:geo:\\)?\\(-?[0-9.]+\\)[,;]\\(-?[0-9.]+\\)" text)
      (format "%s,%s" (match-string 1 text) (match-string 2 text)))))

(defun ecard-sync--squeeze (string)
  "Trim STRING and collapse each run of white space to one space."
  (string-trim (replace-regexp-in-string "[ \t\r\n]+" " " string)))

(defun ecard-sync--value-key (slot value)
  "Return the string that identifies VALUE of property SLOT, or nil.
Two values with the same key are the same piece of contact data, so
a difference that carries no meaning does not make them distinct:
the case of an e-mail address, the punctuation of a phone number,
trailing empty address components, the departments after the
organization name.  A blank value has no key."
  (let ((key
         (pcase slot
           ((or 'email 'fn)
            (downcase (ecard-sync--squeeze
                       (ecard-sync--component-string value))))
           ('tel (let* ((text (ecard-sync--component-string value))
                        (digits (replace-regexp-in-string "[^0-9+]" "" text)))
                   (if (string-empty-p digits)
                       (downcase (ecard-sync--squeeze text))
                     digits)))
           ((or 'adr 'n)
            (let ((parts (mapcar (lambda (part)
                                   (downcase
                                    (ecard-sync--squeeze
                                     (ecard-sync--component-string part))))
                                 (if (listp value)
                                     value
                                   (list "" "" value)))))
              (while (and parts (string-empty-p (car (last parts))))
                (setq parts (butlast parts)))
              (mapconcat #'identity parts "\x1f")))
           ('org (ecard-sync--squeeze
                  (ecard-sync--component-string
                   (if (listp value) (car value) value))))
           ('geo (or (ecard-sync--geo-text value)
                     (ecard-sync--squeeze
                      (ecard-sync--component-string value))))
           ('bday (let ((text (ecard-sync--squeeze
                               (ecard-sync--component-string value))))
                    (if (string-match-p
                         "\\`[0-9]\\{4\\}-?[0-9]\\{2\\}-?[0-9]\\{2\\}\\'" text)
                        (replace-regexp-in-string "-" "" text)
                      text)))
           ;; An Org tag cannot hold what a category can, so a category
           ;; is known by the tag that stands for it.
           ('categories
            (replace-regexp-in-string
             "[^[:alnum:]_@#%]" "_"
             (ecard-sync--squeeze (ecard-sync--component-string value))))
           (_ (ecard-sync--squeeze (ecard-sync--component-string value))))))
    (unless (string-empty-p key)
      key)))

(defun ecard-sync--property-key (slot prop)
  "Return the key of ecard property PROP in SLOT, or nil if it is blank."
  (ecard-sync--value-key slot (ecard-property-value prop)))

;;; Org property families

(defconst ecard-sync--families
  '((email . "EMAIL") (tel . "PHONE") (adr . "ADDRESS"))
  "The vCard slots that hold several values, and their Org property.
The first value is stored under the name itself, the others under
the name with a number: EMAIL, EMAIL2, EMAIL3.  A name with a type,
such as PHONE_WORK or PHONE_WORK2, is read as well.")

(defun ecard-sync--family-properties (name)
  "Return the properties of family NAME in the entry at point.
The result is a list of (PROPERTY TYPE VALUE): the properties
without a type first, by number, then those with a type.  TYPE is
nil or the lower-case type in the property's name.  Properties
without a value are left out."
  (let ((regexp (format "\\`%s\\(?:_\\([A-Z]+\\)\\)?\\([0-9]*\\)\\'" name))
        (case-fold-search nil)
        found)
    (dolist (cell (org-entry-properties nil 'standard))
      (let ((property (upcase (car cell))))
        (when (string-match regexp property)
          (let ((type (match-string 1 property))
                (number (if (string-empty-p (match-string 2 property))
                            1
                          (string-to-number (match-string 2 property))))
                (value (string-trim
                        (or (ecard-sync--clean-string (cdr cell)) ""))))
            (unless (string-empty-p value)
              (push (list (list (if type 1 0) (or type "") number)
                          property (and type (downcase type)) value)
                    found))))))
    (mapcar #'cdr
            (sort found
                  (lambda (a b)
                    (let ((x (car a)) (y (car b)))
                      (or (< (nth 0 x) (nth 0 y))
                          (and (= (nth 0 x) (nth 0 y))
                               (or (string< (nth 1 x) (nth 1 y))
                                   (and (string= (nth 1 x) (nth 1 y))
                                        (< (nth 2 x) (nth 2 y))))))))))))

(defun ecard-sync--org-value (slot text)
  "Return the vCard value of SLOT that the Org property text TEXT stands for."
  (if (eq slot 'adr)
      (if (string-match-p ";" text)
          (split-string text ";")
        (list "" "" text "" "" "" ""))
    text))

(defun ecard-sync--one-line (text)
  "Return TEXT with each line break in it, and the blanks around, as a space."
  (string-trim (replace-regexp-in-string "[ \t]*[\r\n]+[ \t]*" " " text)))

(defun ecard-sync--set-property (name value)
  "Set Org property NAME of the entry at point to VALUE, on one line.
Every property the sync writes goes through here.  A line break in
VALUE becomes a space: a property drawer whose value runs over
several lines is not a drawer to Org any more.  The line is laid out
by `org-property-format', as Org itself writes it."
  (org-set-property name (ecard-sync--one-line value)))

(defun ecard-sync--org-text (slot value)
  "Return the Org property text for VALUE of SLOT.
The text is one line: a line break inside a value, as in a street
of two lines, becomes a space."
  (ecard-sync--one-line
   (if (and (eq slot 'adr) (listp value))
       (mapconcat #'ecard-sync--component-string value ";")
     (ecard-sync--component-string value))))

(defun ecard-sync--write-family (slot name props)
  "Make the Org properties of family NAME hold the values of PROPS.
PROPS is the list of ecard properties of SLOT.  A property of the
entry whose value is among them stays as it is, name and text.  One
whose value is not is deleted, and each value that no property holds
yet goes to the first free name: NAME, NAME2, NAME3."
  (let* ((wanted (delq nil (mapcar (lambda (prop)
                                     (let ((key (ecard-sync--property-key
                                                 slot prop)))
                                       (and key (cons key prop))))
                                   props)))
         (present nil))
    (dolist (item (ecard-sync--family-properties name))
      (let ((key (ecard-sync--value-key
                  slot (ecard-sync--org-value slot (nth 2 item)))))
        (if (and (assoc key wanted) (not (member key present)))
            (push key present)
          (org-delete-property (nth 0 item)))))
    (let ((taken (mapcar #'car (ecard-sync--family-properties name)))
          (number 1))
      (dolist (cell wanted)
        (unless (member (car cell) present)
          (push (car cell) present)
          (let (property)
            (while (progn
                     (setq property (if (= number 1)
                                        name
                                      (format "%s%d" name number))
                           number (1+ number))
                     (member property taken)))
            (ecard-sync--set-property
             property
             (ecard-sync--org-text slot
                                   (ecard-property-value (cdr cell))))))))))

(defun ecard-sync--write-property (name text slot)
  "Set Org property NAME of the entry at point to TEXT, or delete it.
A nil or blank TEXT deletes the property.  Nothing is written when
the property already holds that value of SLOT, however it spells it."
  (let ((current (org-entry-get (point) name)))
    (cond
     ((or (null text) (string-blank-p text))
      (when current
        (org-delete-property name)))
     ((not (and current
                (equal (ecard-sync--value-key slot current)
                       (ecard-sync--value-key slot text))))
      (ecard-sync--set-property name text)))))

(defun ecard-sync--entry-body ()
  "Return the text below the meta-data of the entry at point, or nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (org-entry-end-position)))
      (org-end-of-meta-data t)
      (let ((text (string-trim
                   (buffer-substring-no-properties (min (point) end) end))))
        (unless (string-empty-p text)
          text)))))

;;; Org-to-ecard conversion

;;;###autoload
(defun ecard-sync-org-to-ecard ()
  "Convert current org headline to ecard object.
Returns a new ecard object with properties extracted from org entry.
Every property of a family in `ecard-sync--families' becomes one
value: EMAIL, EMAIL2 and EMAIL_WORK give three EMAIL properties, the
last with the parameter TYPE=work."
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
           (org-name (ecard-sync--clean-string (cdr (assoc "ORG" props))))
           (note (ecard-sync--clean-string (ecard-sync--entry-body)))
           (birthday (ecard-sync--clean-string (cdr (assoc "BIRTHDAY" props))))
           (location (ecard-sync--clean-string (cdr (assoc "LOCATION" props))))
           (org-id (cdr (assoc "ID" props)))
           (vc (ecard-create :fn fn :n n)))

      ;; Add the values of each family, in the order of their properties
      (dolist (family ecard-sync--families)
        (let ((slot (car family))
              seen)
          (dolist (item (ecard-sync--family-properties (cdr family)))
            (let* ((value (ecard-sync--org-value slot (nth 2 item)))
                   (key (ecard-sync--value-key slot value)))
              (when (and key (not (member key seen)))
                (push key seen)
                (ecard-add-property
                 vc slot value
                 (and (nth 1 item)
                      (list (cons "TYPE" (nth 1 item))))))))))

      ;; Add organization
      (when (and org-name (not (string-blank-p org-name)))
        (ecard-set-property vc 'org (list (string-trim org-name))))

      ;; Add note
      (when (and note (not (string-empty-p note)))
        (ecard-set-property vc 'note note))

      ;; Add birthday
      (when (and birthday (not (string-blank-p birthday)))
        (ecard-set-property vc 'bday (string-trim birthday)))

      ;; Add location as GEO
      (when (and location (not (string-empty-p location)))
        (let ((geo-uri (ecard-sync--parse-location location)))
          (when geo-uri
            (ecard-set-property vc 'geo geo-uri))))

      ;; Add tags as categories
      (when tags
        (ecard-set-property vc 'categories
                            (mapcar #'substring-no-properties tags)))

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
  "Make the current org headline hold what ecard object VC holds.
If UPDATE-ID is non-nil, also update the org :ID property from the vCard UID.

The entry mirrors VC in everything that the sync maps: a value that
VC lacks is removed from the entry, which is how a deletion on the
server reaches Org.  The headline is the exception: it is never
rewritten from the vCard's FN."
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  (unless (ecard-p vc)
    (user-error "Argument must be an ecard object"))

  (save-excursion
    (org-back-to-heading t)

    (let ((uid (ecard-get-property-value vc 'uid))
          (org-name (ecard-get-property-value vc 'org))
          (note (ecard-get-property-value vc 'note))
          (bday (ecard-get-property-value vc 'bday))
          (geo (ecard-get-property-value vc 'geo))
          (categories (apply #'append
                             (mapcar (lambda (value)
                                       (if (listp value) value (list value)))
                                     (ecard-get-property-values
                                      vc 'categories)))))

      ;; Update org ID if requested (when adopting server's UID)
      (when (and update-id uid)
        (ecard-sync--set-property "ID" uid))

      ;; EMAIL, EMAIL2, ..., PHONE, PHONE2, ..., ADDRESS, ADDRESS2, ...
      (dolist (family ecard-sync--families)
        (ecard-sync--write-family (car family) (cdr family)
                                  (ecard--slot-value vc (car family))))

      (ecard-sync--write-property
       "ORG" (and org-name
                  (ecard-sync--component-string
                   (if (listp org-name) (car org-name) org-name)))
       'org)
      (ecard-sync--write-property "BIRTHDAY" bday 'bday)
      (ecard-sync--write-property
       "LOCATION" (and geo (ecard-sync--geo-text geo)) 'geo)

      ;; The body is the NOTE.  A legacy :NOTE: property gives way to it.
      (org-back-to-heading t)
      (let ((body (ecard-sync--entry-body))
            (text (and note (not (string-blank-p note)) (string-trim note))))
        (when (and text (org-entry-get (point) "NOTE"))
          (org-delete-property "NOTE"))
        (unless (equal (and body (ecard-sync--squeeze body))
                       (and text (ecard-sync--squeeze text)))
          (org-back-to-heading t)
          (let ((body-end (org-entry-end-position)))
            (org-end-of-meta-data t)
            (delete-region (min (point) body-end) body-end)
            (when text
              (insert text "\n")))))

      ;; Set tags from CATEGORIES
      (org-back-to-heading t)
      (let ((tags (delete-dups
                   (delq nil (mapcar (lambda (category)
                                       (and (stringp category)
                                            (ecard-sync--value-key
                                             'categories category)))
                                     categories)))))
        (unless (equal (sort (copy-sequence tags) #'string<)
                       (sort (mapcar #'substring-no-properties
                                     (org-get-tags nil t))
                             #'string<))
          (org-set-tags tags))))))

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

;;; Last-synced state

(defcustom ecard-sync-base-property "SYNC_BASE"
  "Org property that records what an entry held when it was last synced.
The value names, for each property that the sync maps, the values
that Org and the server agreed on, each as a short hash.  With that
record the next sync can tell a value that one side has added from a
value that the other side has deleted, and so carry a deletion over
instead of bringing the value back.

An entry without the property has not been synced by this version:
its first sync keeps every value that either side has."
  :type 'string
  :group 'ecard-sync)

(defconst ecard-sync--base-slots '(email tel adr org note bday geo categories)
  "The slots whose last-synced values are recorded.")

(defun ecard-sync--key-hash (key)
  "Return the short hash that stands for value key KEY in the record."
  (substring (md5 (encode-coding-string key 'utf-8)) 0 8))

(defun ecard-sync--slot-keys (vc slot)
  "Return the keys of the values of SLOT in ecard VC, each once, in order."
  (let (keys)
    (dolist (prop (ecard--slot-value vc slot))
      (let ((value (ecard-property-value prop)))
        (dolist (item (if (and (eq slot 'categories) (listp value))
                          value
                        (list value)))
          (let ((key (ecard-sync--value-key slot item)))
            (when (and key (not (member key keys)))
              (push key keys))))))
    (nreverse keys)))

(defun ecard-sync--base-of (vc)
  "Return the record of ecard VC: an alist of (SLOT . HASHES)."
  (mapcar (lambda (slot)
            (cons slot (mapcar #'ecard-sync--key-hash
                               (ecard-sync--slot-keys vc slot))))
          ecard-sync--base-slots))

(defun ecard-sync--format-base (base)
  "Return the text of record BASE for `ecard-sync-base-property'."
  (mapconcat #'identity
             (cons "1"
                   (delq nil
                         (mapcar (lambda (cell)
                                   (and (cdr cell)
                                        (format "%s=%s" (car cell)
                                                (mapconcat #'identity
                                                           (cdr cell) ","))))
                                 base)))
             " "))

(defun ecard-sync--parse-base (text)
  "Return the record that TEXT of `ecard-sync-base-property' holds.
Return nil when TEXT is nil or not in a format this version knows,
so that such an entry is merged as one that was never synced."
  (let ((words (and text (split-string text "[ \t]+" t))))
    (when (equal (car words) "1")
      (mapcar (lambda (slot)
                (let ((prefix (format "%s=" slot)))
                  (cons slot
                        (cl-some (lambda (word)
                                   (and (string-prefix-p prefix word)
                                        (split-string
                                         (substring word (length prefix))
                                         "," t)))
                                 (cdr words)))))
              ecard-sync--base-slots))))

;;; Merge

(defun ecard-sync--keyed (vc slot)
  "Return the values of SLOT in ecard VC as an alist of (KEY . PROPERTY).
Blank values and repeated ones are left out."
  (let (cells)
    (dolist (prop (ecard--slot-value vc slot))
      (let ((key (ecard-sync--property-key slot prop)))
        (when (and key (not (assoc key cells)))
          (push (cons key prop) cells))))
    (nreverse cells)))

(defun ecard-sync--merge-values (slot local-vc server-vc base)
  "Merge the values of the many-valued SLOT of LOCAL-VC and SERVER-VC.
Return the list of properties of the result.

A value that both sides have is kept, as the server's property, which
carries the parameters that Org cannot hold.  A value that one side
alone has is kept as well, unless BASE shows that both sides had it
at the last sync: then the other side has deleted it since, and it
goes.  Without BASE nothing is ever taken for a deletion."
  (let* ((local (ecard-sync--keyed local-vc slot))
         (server (ecard-sync--keyed server-vc slot))
         (known (and base (cdr (assq slot base))))
         (kept-p (lambda (key other)
                   (or (assoc key other)
                       (null base)
                       (not (member (ecard-sync--key-hash key) known)))))
         (from-server (cl-remove-if-not
                       (lambda (cell) (funcall kept-p (car cell) local))
                       server))
         (from-local (cl-remove-if-not
                      (lambda (cell) (funcall kept-p (car cell) server))
                      local)))
    (mapcar #'cdr
            (if ecard-sync-prefer-local
                (append (mapcar (lambda (cell)
                                  (or (assoc (car cell) server) cell))
                                from-local)
                        (cl-remove-if (lambda (cell) (assoc (car cell) local))
                                      from-server))
              (append from-server
                      (cl-remove-if (lambda (cell) (assoc (car cell) server))
                                    from-local))))))

(defun ecard-sync--merge-value (slot local-vc server-vc base)
  "Merge the single value of SLOT of LOCAL-VC and SERVER-VC.
Return a list of one property, or nil.

When both sides hold the same value, the server's property stands.
Otherwise BASE decides: the side that still holds what both held at
the last sync has not changed, so the other side's value stands,
even when that is no value at all.  Where BASE cannot decide, the
side that `ecard-sync-prefer-local' names wins if it has a value,
and the other side if it has none (H-SYNC-4)."
  (let* ((local (car (ecard-sync--keyed local-vc slot)))
         (server (car (ecard-sync--keyed server-vc slot)))
         (known (car (cdr (assq slot base))))
         (same-p (lambda (cell)
                   (equal (and cell (ecard-sync--key-hash (car cell)))
                          known)))
         (winner (cond
                  ((equal (car local) (car server)) server)
                  ((and base (funcall same-p local)) server)
                  ((and base (funcall same-p server)) local)
                  (ecard-sync-prefer-local (or local server))
                  (t (or server local)))))
    (and winner (list (cdr winner)))))

(defun ecard-sync--merge-categories (local-vc server-vc base)
  "Merge the categories of LOCAL-VC and SERVER-VC as a set.
Return the list of properties of the result.  Each category is kept
or dropped as `ecard-sync--merge-values' keeps or drops a value.  If
the result is the set that the server has, the server's properties
are returned as they are."
  (let* ((local (ecard-sync--slot-keys local-vc 'categories))
         (server (ecard-sync--slot-keys server-vc 'categories))
         (known (and base (cdr (assq 'categories base))))
         (kept-p (lambda (key other)
                   (or (member key other)
                       (null base)
                       (not (member (ecard-sync--key-hash key) known)))))
         (merged (append
                  (cl-remove-if-not (lambda (key) (funcall kept-p key local))
                                    server)
                  (cl-remove-if (lambda (key)
                                  (or (member key server)
                                      (not (funcall kept-p key server))))
                                local))))
    (cond
     ((null merged) nil)
     ((equal merged server) (ecard--slot-value server-vc 'categories))
     (t (list (ecard-property :name "CATEGORIES" :value merged))))))

(defun ecard-sync--merge-ecards (local-vc server-vc &optional base)
  "Merge LOCAL-VC and SERVER-VC.
Returns new ecard object with the properties that the sync maps.
BASE is the record of the last sync (see
`ecard-sync-base-property'), or nil if there is none.

No value that either side has is lost:

- E-mail addresses, phone numbers and addresses are combined; see
  `ecard-sync--merge-values'.  Categories are combined as a set.
- ORG, NOTE, BDAY and GEO hold one value each; see
  `ecard-sync--merge-value'.
- The name is Org's: the headline is never rewritten from a vCard,
  so the server's FN stands only when LOCAL-VC has none.  The
  server's N stands as long as it belongs to the same FN, and a
  blank N of the server's stays blank: that card is a company's.

Only BASE lets a value go, and only a value that both sides had at
the last sync and one of them has deleted since.

Extended properties (X-* slots) are carried over from the preferred
side, or from the other side when that one has none.

The merged vCard's REV is the SERVER's REV.  The caller
\(`ecard-sync--do-entry') stamps a fresh REV only when the merge
changes what the server holds — see H-SYNC-2.  This keeps REV
meaningful as a content fingerprint rather than a sync-event
timestamp."
  (let ((merged (ecard)))

    ;; Set VERSION:4.0
    (setf (ecard-version merged)
          (list (ecard-property :name "VERSION" :value "4.0")))

    (let* ((local-fn (ecard-sync--keyed local-vc 'fn))
           (server-fn (ecard-sync--keyed server-vc 'fn))
           (local-n (ecard-sync--keyed local-vc 'n))
           (server-n (ecard-sync--keyed server-vc 'n))
           (fn (car (or local-fn server-fn)))
           ;; A card whose N is there and blank is not a person's: a
           ;; company, as Apple writes one.  The headline of such an
           ;; entry is not a personal name, so none is made of it.
           (nameless (and (null server-n)
                          (ecard--slot-value server-vc 'n)
                          t))
           (n (and (not nameless)
                   (car (if (and local-fn
                                 (not (equal (caar local-fn)
                                             (caar server-fn))))
                            (or local-n server-n)
                          (or server-n local-n))))))
      (when fn
        (ecard--set-slot-value merged 'fn (list (cdr fn))))
      (when n
        (ecard--set-slot-value merged 'n (list (cdr n)))))

    (dolist (slot '(email tel adr))
      (ecard--set-slot-value
       merged slot (ecard-sync--merge-values slot local-vc server-vc base)))

    (dolist (slot '(org note bday geo))
      (ecard--set-slot-value
       merged slot (ecard-sync--merge-value slot local-vc server-vc base)))

    (ecard--set-slot-value
     merged 'categories
     (ecard-sync--merge-categories local-vc server-vc base))

    (let ((uid (if ecard-sync-prefer-local
                   (or (ecard-sync--keyed local-vc 'uid)
                       (ecard-sync--keyed server-vc 'uid))
                 (or (ecard-sync--keyed server-vc 'uid)
                     (ecard-sync--keyed local-vc 'uid)))))
      (when uid
        (ecard--set-slot-value merged 'uid (list (cdar uid)))))

    ;; Extended (X-*) properties: the preferred side's, else the other's.
    (let ((local-ext (ecard-extended local-vc))
          (server-ext (ecard-extended server-vc)))
      (setf (ecard-extended merged)
            (if ecard-sync-prefer-local
                (or local-ext server-ext)
              (or server-ext local-ext))))

    ;; Carry the server's REV through unchanged.  The caller decides
    ;; whether to bump it (H-SYNC-2).  Falling back to the local REV
    ;; when the server has none keeps a brand-new local-only vCard
    ;; from losing its REV slot entirely.
    (let ((rev-source-prop
           (or (car (ecard--slot-value server-vc 'rev))
               (car (ecard--slot-value local-vc 'rev)))))
      (when rev-source-prop
        (ecard-set-property merged 'rev
                            (ecard-property-value rev-source-prop))))

    merged))

;;; The server's text

;; A vCard on the server holds more than the sync maps: photographs,
;; labels, the parameters of each value, properties of other clients.
;; Parsing such a card and writing it out again cannot be trusted to
;; return every line as it was.  So the sync never rewrites the card.
;; It takes the server's own text, changes the lines of the values
;; that the merge changed, and leaves every other line as it stands.

(defconst ecard-sync--line-slots
  '(("FN" . fn) ("N" . n) ("EMAIL" . email) ("TEL" . tel) ("ADR" . adr)
    ("ORG" . org) ("NOTE" . note) ("BDAY" . bday) ("GEO" . geo)
    ("CATEGORIES" . categories) ("UID" . uid) ("REV" . rev))
  "The vCard properties that the sync maps, and the slot of each.")

(defun ecard-sync--logical-lines (text)
  "Split vCard TEXT into its logical lines.
A logical line keeps the line breaks of its folding, as newlines."
  (let (lines)
    (dolist (line (split-string text "\r\n\\|\n\\|\r" t))
      (if (and lines (string-match-p "\\`[ \t]" line))
          (setcar lines (concat (car lines) "\n" line))
        (push line lines)))
    (nreverse lines)))

(defun ecard-sync--line-group (line)
  "Return the group of logical LINE in lower case, or nil."
  (and (string-match "\\`\\([A-Za-z0-9-]+\\)\\.[^;:]+[;:]" line)
       (downcase (match-string 1 line))))

(defun ecard-sync--line-property (line)
  "Return logical LINE as an ecard property, if the sync maps it.
Return nil for any other line, and for one that cannot be parsed."
  (let ((unfolded (replace-regexp-in-string "\n[ \t]" "" line)))
    (when (and (string-match "\\`\\(?:[A-Za-z0-9-]+\\.\\)?\\([^;:]+\\)[;:]"
                             unfolded)
               (assoc (upcase (match-string 1 unfolded))
                      ecard-sync--line-slots))
      (condition-case nil
          (let ((plist (ecard--parse-property-line unfolded)))
            (ecard-property :group (plist-get plist :group)
                            :name (plist-get plist :name)
                            :parameters (plist-get plist :parameters)
                            :value (plist-get plist :value)))
        (error nil)))))

(defun ecard-sync--property-slot (prop)
  "Return the slot of mapped ecard property PROP."
  (cdr (assoc (ecard-property-name prop) ecard-sync--line-slots)))

(defun ecard-sync--text-ecard (text)
  "Return an ecard that holds the mapped properties of vCard TEXT.
Of a property that the sync takes to have one value, only the first
is taken.  Blank values are left out, except that of N."
  (let ((vc (ecard)))
    (dolist (line (ecard-sync--logical-lines text))
      (let ((prop (ecard-sync--line-property line)))
        (when prop
          (let* ((slot (ecard-sync--property-slot prop))
                 (current (ecard--slot-value vc slot)))
            (when (and (or (null current)
                           (memq slot '(email tel adr categories)))
                       (or (eq slot 'categories)
                           ;; A blank N says that the card is not a
                           ;; person's; see `ecard-sync--merge-ecards'.
                           (eq slot 'n)
                           (ecard-sync--property-key slot prop)))
              (ecard--set-slot-value vc slot
                                     (append current (list prop))))))))
    vc))

(defun ecard-sync--format-line (prop legacy)
  "Return ecard property PROP as a folded logical line.
LEGACY non-nil asks for the form of vCard 3.0."
  (mapconcat #'identity
             (ecard--fold-line (if legacy
                                   (ecard-compat--format-property-30 prop)
                                 (ecard--format-property prop)))
             "\n"))

(defun ecard-sync--render (text merged)
  "Return vCard TEXT changed to hold what ecard MERGED holds.
The value is a cons (NEW-TEXT . CHANGED).  CHANGED is nil when TEXT
already holds every value of MERGED and no other value of a mapped
property; NEW-TEXT then has the lines of TEXT.

A line of TEXT stays as it is unless MERGED lacks its value.  That
keeps the parameters and the group of a value, and every line that
the sync does not map.  A value that TEXT lacks gets a new line
before the end of the card.  When a line goes, the lines that share
its group go with it: they describe that one value."
  (let* ((lines (ecard-sync--logical-lines text))
         (legacy (let ((case-fold-search t))
                   (cl-some (lambda (line)
                              (string-match-p "\\`VERSION:[ \t]*[23]\\." line))
                            lines)))
         (wanted (mapcar (lambda (cell)
                           (cons (cdr cell)
                                 (ecard-sync--keyed merged (cdr cell))))
                         ecard-sync--line-slots))
         (categories (ecard-sync--slot-keys merged 'categories))
         (server-categories
          (ecard-sync--slot-keys (ecard-sync--text-ecard text) 'categories))
         (same-categories (equal (sort (copy-sequence categories) #'string<)
                                 (sort (copy-sequence server-categories)
                                       #'string<)))
         (categories-line
          (and categories
               (not same-categories)
               (ecard-sync--format-line
                (ecard-property :name "CATEGORIES" :value categories)
                legacy)))
         (seen nil)
         (matched nil)
         (dropped-groups nil)
         (kept-groups nil)
         ;; Each entry is (LINE . MAPPED), LINE nil for a line that goes.
         (entries
          (mapcar
           (lambda (line)
             (let* ((prop (ecard-sync--line-property line))
                    (slot (and prop (ecard-sync--property-slot prop)))
                    (group (ecard-sync--line-group line))
                    (out
                     (cond
                      ((null prop) line)
                      ((eq slot 'categories)
                       (cond (same-categories line)
                             ((memq slot seen) nil)
                             (t categories-line)))
                      ;; Only the first line of a single value is mapped.
                      ((and (memq slot seen)
                            (not (memq slot '(email tel adr))))
                       line)
                      (t
                       (let* ((key (ecard-sync--property-key slot prop))
                              (cells (assq slot wanted))
                              (cell (and key (assoc key (cdr cells)))))
                         (cond
                          (cell
                           (setcdr cells (delq cell (cdr cells)))
                           (push (cons slot key) matched)
                           line)
                          ;; A blank line of a single value takes the
                          ;; value; a second line would break the card.
                          ((and (null key)
                                (not (memq slot '(email tel adr)))
                                (cdr cells))
                           (let ((first (cadr cells)))
                             (setcdr cells (delq first (cdr cells)))
                             (push slot seen)
                             (ecard-sync--format-line (cdr first) legacy)))
                          ;; A blank line holds no value to remove.
                          ((null key) line)
                          ((memq slot '(email tel adr))
                           (and (member (cons slot key) matched) line))
                          ((cdr cells)
                           (let ((first (cadr cells)))
                             (setcdr cells (delq first (cdr cells)))
                             (ecard-sync--format-line (cdr first) legacy)))
                          (t nil)))))))
               (when prop
                 (when (ecard-sync--property-key slot prop)
                   (push slot seen))
                 (when group
                   (if out
                       (push group kept-groups)
                     (push group dropped-groups))))
               (cons out (and prop t))))
           lines))
         (added
          (append
           (and categories-line
                (not (memq 'categories seen))
                (list categories-line))
           (apply #'append
                  (mapcar (lambda (cells)
                            (and (not (eq (car cells) 'categories))
                                 (mapcar (lambda (cell)
                                           (ecard-sync--format-line
                                            (cdr cell) legacy))
                                         (cdr cells))))
                          wanted))))
         (out nil)
         (ended nil))
    (dolist (entry entries)
      (let ((line (car entry)))
        (when (and line
                   (not (cdr entry))
                   (let ((group (ecard-sync--line-group line)))
                     (and group
                          (member group dropped-groups)
                          (not (member group kept-groups)))))
          (setq line nil))
        (when line
          (when (and (not ended)
                     (let ((case-fold-search t))
                       (string-match-p "\\`END:VCARD[ \t]*\\'" line)))
            (setq ended t)
            (dolist (new added)
              (push new out)))
          (push line out))))
    (unless ended
      (dolist (new added)
        (push new out)))
    (setq out (nreverse out))
    (cons (mapconcat #'identity out "\n")
          (not (equal out lines)))))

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

;;; Exclusion and deletion

(defcustom ecard-sync-exclude-tag "NOSYNC"
  "Tag, or property, that keeps a heading out of the sync on purpose.
A heading with this tag, or with a property of this name that has a
value, is never sent to the server.  It is no part of the sync:
`ecard-sync-all-entries' passes over it without a line in the
report, and it does not count as not synced.  Nil turns the
exclusion off."
  :type '(choice (const :tag "No exclusion" nil)
                 (string :tag "Tag or property name"))
  :group 'ecard-sync)

(defcustom ecard-sync-deletions 'ask
  "What to do when a synced contact was deleted on one side.
A contact counts as deleted on the server when its entry carries
`ecard-sync-base-property' and no card has its UID or its name.  It
counts as deleted here when `ecard-sync-buffer' recorded it at an
earlier sync and no heading has its UID any more.

`ask' asks before each deletion is carried over, t carries it over
without asking, and nil only reports it."
  :type '(choice (const :tag "Ask" ask)
                 (const :tag "Delete without asking" t)
                 (const :tag "Report only" nil))
  :group 'ecard-sync)

(defcustom ecard-sync-deletion-limit 10
  "Most deletions that one sync carries over, in each direction.
With more than this many, none is carried over and each is reported:
so many at once more likely mean a wrong address book or a server
that did not list its cards than contacts deleted by hand."
  :type 'integer
  :group 'ecard-sync)

(defcustom ecard-sync-state-directory
  (locate-user-emacs-file "ecard-sync/")
  "Directory of the records that `ecard-sync-buffer' keeps.
A record lists the UIDs that a file and an address book both held at
the last sync.  A card whose UID is listed and that no heading has
any more was deleted here.  Nil keeps no record, and then such a
card is pulled in again as a new contact."
  :type '(choice (const :tag "Keep no record" nil) directory)
  :group 'ecard-sync)

(defvar ecard-sync--gone-function nil
  "Function that takes over when the card of the entry at point is gone.
Called with the entry's name, with point on its heading.
`ecard-sync-all-entries' binds it to settle such entries after its
walk.  When nil, `ecard-sync--card-gone' asks at once.")

(defun ecard-sync--excluded-p ()
  "Return non-nil when the heading at point is excluded on purpose.
See `ecard-sync-exclude-tag'."
  (and ecard-sync-exclude-tag
       (or (member ecard-sync-exclude-tag (org-get-tags nil t))
           (let ((value (org-entry-get nil ecard-sync-exclude-tag)))
             (and value (not (string-blank-p value)))))))

(defun ecard-sync--confirm-deletion (prompt)
  "Return non-nil when the deletion that PROMPT describes may be made.
See `ecard-sync-deletions'."
  (pcase ecard-sync-deletions
    ('nil nil)
    ('ask (yes-or-no-p prompt))
    (_ t)))

(defun ecard-sync--delete-entry ()
  "Delete the entry at point, with everything below its heading."
  (org-back-to-heading t)
  (delete-region (point) (save-excursion (org-end-of-subtree t t) (point))))

(defun ecard-sync--entry-signature ()
  "Return the text of the entry at point, without what every sync rewrites.
Two signatures of an entry differ when the sync changed the entry."
  (save-excursion
    (org-back-to-heading t)
    (let ((text (buffer-substring-no-properties
                 (point) (org-entry-end-position)))
          (case-fold-search t))
      (replace-regexp-in-string
       "[ \t]+" " "
       (replace-regexp-in-string
        (format "^[ \t]*:\\(?:SYNCED\\|%s\\):.*\n?"
                (regexp-quote ecard-sync-base-property))
        "" text)))))

(defun ecard-sync--card-gone (fn)
  "Settle the entry at point, named FN, whose card is gone from the server.
Return what `ecard-sync--do-entry' returns for it."
  (cond
   (ecard-sync--gone-function
    (org-back-to-heading t)
    (funcall ecard-sync--gone-function fn)
    (list :remote 'gone :local 'deferred))
   ((ecard-sync--confirm-deletion
     (format "The card of \"%s\" is gone from the server.  Delete this entry? "
             fn))
    (ecard-sync--delete-entry)
    (message "Deleted \"%s\": its card is gone from the server" fn)
    (list :remote 'gone :local 'deleted))
   (t
    (message "Kept \"%s\", whose card is gone from the server; %s"
             fn (format "remove its :%s: property to send it up again"
                        ecard-sync-base-property))
    (list :remote 'gone :local 'kept))))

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
  (when (save-excursion (org-back-to-heading t) (ecard-sync--excluded-p))
    (user-error "This entry is excluded from the sync by %s"
                ecard-sync-exclude-tag))
  (when (ecard-sync--second-drawer-p)
    (user-error "This entry has two property drawers in a row; merge them first"))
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
local stub.  Failures now leave the org buffer untouched.

Return a plist (:remote R :local L).  R is `created' when a card was
made, `changed' when the server's card was changed, `gone' when the
card of a synced entry is no longer there, and nil when the server
was left as it is.  L is `changed' when the sync changed the entry,
and for a card that is gone `deleted', `kept' or `deferred'."
  (save-excursion
    (org-back-to-heading t)
    (let* ((before (ecard-sync--entry-signature))
           (gone nil)
           (addressbook (ecard-sync--get-addressbook))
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
                ;; An entry that was synced before, and whose card is
                ;; no longer there: the contact was deleted on the
                ;; server.  Sending it up again would undo that.
                (if (org-entry-get (point) ecard-sync-base-property)
                    (setq gone t)
                  (setq action "created on server with org ID")))))))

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

      ;; Merge against the server's own text where there is one, so
      ;; that the values compared are the ones `ecard-sync--render'
      ;; will find in its lines.
      (if gone
          (ecard-sync--card-gone local-fn)
        (let* ((server-text (and server-resource
                                 (oref server-resource ecard-data)))
               (server-text (and server-text
                                 (not (string-blank-p server-text))
                                 server-text))
               (server-mapped (if server-text
                                  (ecard-sync--text-ecard server-text)
                                server-vc))
               (base (ecard-sync--parse-base
                      (org-entry-get (point) ecard-sync-base-property)))
               (server-rev (when server-mapped
                             (ecard-get-property-value server-mapped 'rev)))
               (ecard-sync-prefer-local
                (ecard-sync--determine-prefer-local synced-string server-rev))
               (final-vc (if server-mapped
                             (ecard-sync--merge-ecards local-vc server-mapped base)
                           local-vc))
               (rendered nil))

          ;; Ensure UID is set
          (ecard-set-property final-vc 'uid uid)

          ;; H-SYNC-2: stamp a fresh REV only when the merge changes what
          ;; the server holds.  A brand-new contact (no `server-vc') has
          ;; nothing to compare against and still needs a REV.
          (cond
           (server-text
            (setq rendered (ecard-sync--render server-text final-vc))
            (when (cdr rendered)
              (ecard-set-property
               final-vc 'rev (format-time-string "%Y%m%dT%H%M%SZ" nil t))
              (setq rendered (ecard-sync--render server-text final-vc))))
           (server-vc
            (ecard-sync--stamp-rev-if-changed final-vc server-vc))
           ((not (ecard-get-property-value final-vc 'rev))
            (ecard-set-property
             final-vc 'rev (format-time-string "%Y%m%dT%H%M%SZ" nil t))))

          ;; H-SYNC-8: PUT BEFORE any buffer mutation.  The `let*' binding
          ;; is intentionally sequential so a failure of the PUT raises
          ;; before we touch a single org property.
          (let* ((path (if server-resource
                           (oref server-resource url)
                         (concat (url-hexify-string uid) ".vcf")))
                 (le (if server-resource
                         (oref server-resource line-endings)
                       'crlf))
                 (etag (and server-resource (oref server-resource etag)))
                 (new-resource
                  (cond
                   ;; The server already holds the merged values.
                   ((and rendered (not (cdr rendered)))
                    server-resource)
                   (rendered
                    (let ((text (car rendered)))
                      (ecard-carddav-put-data
                       addressbook path text
                       (if (string-match-p "^VERSION:[ \t]*4" text) "4.0" "3.0")
                       etag le
                       ;; The cache wants what the server now holds; if the
                       ;; card does not parse, the merged values stand in.
                       (condition-case nil
                           (ecard-compat-parse text)
                         (error final-vc)))))
                   (t
                    (ecard-carddav-put-ecard addressbook path final-vc etag le))))
                 (server-uid-after-put
                  (and (ecard-carddav-resource-p new-resource)
                       (let ((vc (oref new-resource ecard)))
                         (and vc (ecard-get-property-value vc 'uid)))))
                 ;; If the server normalized the UID on PUT, the org entry
                 ;; must adopt that form; otherwise the next sync's
                 ;; UID-based lookup would miss.
                 (final-uid (or server-uid-after-put uid)))
            (unless (eq new-resource server-resource)
              (ecard-sync--replace-cached-resource server-resource new-resource))

            ;; PUT succeeded; now safe to mutate the buffer.
            (when preserve-old-id
              (ecard-sync--set-property "OLD_ID" preserve-old-id))
            (when update-org-id
              (ecard-sync--set-property "ID" final-uid))
            (when (and final-uid
                       (not (equal final-uid
                                   (ecard-get-property-value final-vc 'uid))))
              (ecard-set-property final-vc 'uid final-uid))
            (ecard-sync-ecard-to-org final-vc)

            (org-back-to-heading t)
            (ecard-sync--set-property "SYNCED"
				      (format-time-string "[%Y-%m-%d %a %H:%M]"))
            ;; Both sides now hold FINAL-VC: that is what the next sync
            ;; measures additions and deletions against.
            (ecard-sync--set-property ecard-sync-base-property
				      (ecard-sync--format-base
				       (ecard-sync--base-of final-vc)))

            (message "Synced \"%s\": %s" local-fn action)
            (list :remote (cond ((null server-resource) 'created)
                                ((eq new-resource server-resource) nil)
                                (t 'changed))
                  :local (unless (equal before (ecard-sync--entry-signature))
                           'changed))))))))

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

(defcustom ecard-sync-entry-properties
  '("EMAIL" "PHONE" "ADDRESS" "ID" "SYNCED")
  "Org property names whose presence marks a heading as a contact.
A heading qualifies for `ecard-sync-all-entries' if it carries the
`ecard-sync-entry-tag' OR has a value for at least one of these
properties.  A name stands for its numbered and typed forms as well:
PHONE for PHONE2 and PHONE_WORK, ADDRESS for ADDRESS3.

ID and SYNCED are listed because, in a file of contacts, a heading
that was given an ID or was synced before is a contact even when it
has no address of any kind yet.  Where headings that are not contacts
carry an ID, remove the two from this list, or mark those headings
with `ecard-sync-exclude-tag'."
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

(defun ecard-sync--has-property-p (name)
  "Return non-nil when the entry at point has a value for property NAME.
The numbered and typed forms of NAME count: NAME2, NAME_WORK."
  (let ((regexp (format "\\`%s\\(?:_[A-Z]+\\)?[0-9]*\\'"
                        (regexp-quote (upcase name))))
        (case-fold-search nil))
    (cl-some (lambda (cell)
               (and (string-match-p regexp (upcase (car cell)))
                    (stringp (cdr cell))
                    (not (string-blank-p (cdr cell)))))
             (org-entry-properties nil 'standard))))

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
        (cl-some #'ecard-sync--has-property-p
                 ecard-sync-entry-properties)))))

(defun ecard-sync--second-drawer-p ()
  "Return non-nil when the entry at point has two property drawers in a row.
Org reads only the first, so whatever the second holds, often the
:ID: and the addresses, is not seen, and a sync would write the
server's values into the first a second time."
  (save-excursion
    (org-back-to-heading t)
    (let ((block (org-get-property-block)))
      (and block
           (progn
             (goto-char (cdr block))
             (forward-line 1)
             (let ((case-fold-search t))
               (looking-at-p "[ \t]*:PROPERTIES:[ \t]*$")))))))

(defun ecard-sync--skip-reason ()
  "Return nil when the heading at point is to be synced.
Otherwise return a list (KIND REASON FIX): KIND is `excluded' for a
heading left out on purpose, `second-drawer' for one that cannot be
read rightly, and `not-contact' for one that is not taken for a
contact; REASON says why, and FIX what to change."
  (cond
   ((ecard-sync--excluded-p)
    (list 'excluded
          (format "left out on purpose by %s" ecard-sync-exclude-tag)
          (format "remove %s from it to sync it" ecard-sync-exclude-tag)))
   ((ecard-sync--second-drawer-p)
    (list 'second-drawer
          "it has two property drawers in a row, and Org reads only the first"
          "move the properties of the second drawer into the first, and delete the second"))
   ((ecard-sync--entry-is-contact-p) nil)
   (t
    (list 'not-contact
          (if (functionp ecard-sync-entry-predicate)
              "`ecard-sync-entry-predicate' does not take it for a contact"
            (format "not taken for a contact: it has %sno value for any of %s"
                    (if ecard-sync-entry-tag
                        (format "no tag %s and " ecard-sync-entry-tag)
                      "")
                    (mapconcat #'identity ecard-sync-entry-properties ", ")))
          (concat
           (if (functionp ecard-sync-entry-predicate)
               "change the predicate"
             (format "give it %sone of these properties"
                     (if ecard-sync-entry-tag
                         (format "the tag %s or " ecard-sync-entry-tag)
                       "")))
           (if ecard-sync-exclude-tag
               (format ", or the tag %s to leave it out on purpose"
                       ecard-sync-exclude-tag)
             ""))))))

(defvar ecard-sync--error-log-buffer-name "*ecard-sync errors*"
  "Name of the buffer where `ecard-sync-all-entries' logs failures.")

(defvar ecard-sync--log-lines 0
  "Number of lines that the sync in progress has logged.")

(defvar ecard-sync--log-header nil
  "Line to log before the first line of the sync in progress, or nil.")

(defun ecard-sync--log (heading line kind reason &optional fix)
  "Log one line about HEADING, at LINE, to the error log buffer.
KIND is a symbol that names what happened, REASON says why, and FIX
what to do about it.  LINE and FIX may be nil."
  (with-current-buffer (get-buffer-create ecard-sync--error-log-buffer-name)
    (goto-char (point-max))
    (when (and ecard-sync--log-header (zerop ecard-sync--log-lines))
      (insert ecard-sync--log-header "\n"))
    (insert (format "[%s] %s%s :: %s :: %s%s\n"
                    (format-time-string "%Y-%m-%d %H:%M:%S")
                    (or heading "<no heading>")
                    (if line (format " (line %d)" line) "")
                    kind reason
                    (if fix (concat "  Fix: " fix) ""))))
  (setq ecard-sync--log-lines (1+ ecard-sync--log-lines)))

(defun ecard-sync--error-fix (err)
  "Return what to do about ERR, a condition that stopped the sync of an entry."
  (let ((status (and (consp err) (cl-find-if #'integerp (cdr err)))))
    (cond
     ((or (eq (car-safe err) 'ecard-carddav-conflict-error)
          (eql status 412))
      "the card changed on the server meanwhile; sync the entry again")
     ((memq status '(401 403))
      "check the user name, password and rights of `ecard-sync-server'")
     ((eql status 400)
      (concat "the server refused the card as invalid; look for a malformed"
              " value among the entry's properties, then run"
              " `ecard-sync-entry' on it"))
     ((and status (>= status 500))
      "the server failed; see its log, then sync again")
     (t
      (concat "run `ecard-sync-entry' on the heading, with `debug-on-error'"
              " set, to see where it fails")))))

(defun ecard-sync--log-error (heading err &optional line)
  "Append a one-line summary of ERR (and HEADING) to the error log buffer.
LINE, if given, is the line of the heading.  Each call records both
the message form and the underlying signal data, because
`error-message-string' on a structured signal like
`ecard-carddav-http-error' would otherwise lose the status code that
makes the failure actionable (H-SYNC-6)."
  (ecard-sync--log heading line
                   (or (and (consp err) (symbolp (car err)) (car err))
                       'error)
                   (format "%S" err)
                   (ecard-sync--error-fix err)))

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

(defun ecard-sync--settle-gone (gone hold)
  "Settle GONE, the entries whose card is gone from the server.
GONE is a list of (MARKER . NAME).  An entry is deleted when
`ecard-sync-deletions' allows it; no entry is deleted when HOLD is
non-nil or there are more than `ecard-sync-deletion-limit'.  Each
entry that stays is logged.  Return (DELETED . KEPT), two numbers."
  (let ((deleted 0) (kept 0)
        (many (> (length gone) ecard-sync-deletion-limit)))
    ;; From the end of the buffer, so that the lines logged stay right.
    (dolist (cell (sort (copy-sequence gone)
                        (lambda (a b) (> (car a) (car b)))))
      (save-excursion
        (goto-char (car cell))
        (if (and (not hold) (not many)
                 (ecard-sync--confirm-deletion
                  (format "The card of \"%s\" is gone from the server.  Delete this entry? "
                          (cdr cell))))
            (progn
              (ecard-sync--delete-entry)
              (setq deleted (1+ deleted)))
          (setq kept (1+ kept))
          (ecard-sync--log
           (cdr cell) (line-number-at-pos nil t) 'card-gone
           (cond
            (many
             (format "its card is gone from the server, as with %d entries in all, more than `ecard-sync-deletion-limit'; none was deleted"
                     (length gone)))
            (hold "its card is gone from the server; the sync stopped early, so the entry was kept")
            (t "its card is gone from the server; the entry was kept"))
           (format "delete the entry, or remove its :%s: property to send it up again"
                   ecard-sync-base-property))))
      (set-marker (car cell) nil))
    (cons deleted kept)))

(defun ecard-sync--walk ()
  "Sync every contact of the current buffer with its card.
Return the status plist that `ecard-sync-all-entries' describes."
  (let ((count 0) (errors 0) (skipped 0) (excluded 0)
        (unchanged 0) (created 0) (remote 0) (local 0)
        (consecutive-errors 0)
        (aborted nil)
        (gone nil))
    (let ((ecard-sync--gone-function
           (lambda (fn) (push (cons (point-marker) fn) gone))))
      (save-excursion
        (org-map-entries
         (lambda ()
           (unless aborted
             (let ((heading (org-get-heading t t t t))
                   (line (line-number-at-pos nil t))
                   ;; H-SYNC-5: skip headings that don't look like a
                   ;; contact, and say why.
                   (skip (ecard-sync--skip-reason)))
               (if skip
                   ;; A heading left out on purpose is no part of the
                   ;; sync: it is counted, and nothing is logged.
                   (if (eq (car skip) 'excluded)
                       (setq excluded (1+ excluded))
                     (if (eq (car skip) 'second-drawer)
                         (setq errors (1+ errors))
                       (setq skipped (1+ skipped)))
                     (ecard-sync--log heading line (nth 0 skip)
                                      (nth 1 skip) (nth 2 skip)))
                 (condition-case err
                     (let* ((result (ecard-sync--do-entry))
                            (there (plist-get result :remote))
                            (here (plist-get result :local)))
                       (setq consecutive-errors 0)
                       (unless (eq there 'gone)
                         (setq count (1+ count))
                         (pcase there
                           ('created (setq created (1+ created)))
                           ('changed (setq remote (1+ remote))))
                         (when here (setq local (1+ local)))
                         (unless (or there here)
                           (setq unchanged (1+ unchanged)))))
                   ;; `quit' propagates cleanly so C-g actually
                   ;; interrupts mid-loop (H-SYNC-6).
                   (quit
                    (setq aborted 'quit)
                    (signal (car err) (cdr err)))
                   ;; Fatal server condition: log, mark aborted,
                   ;; stop walking.
                   (ecard-carddav-http-error
                    (setq errors (1+ errors))
                    (ecard-sync--log-error heading err line)
                    (when (ecard-sync--abort-on-fatal-p err)
                      (setq aborted 'fatal)))
                   (error
                    (setq errors (1+ errors)
                          consecutive-errors (1+ consecutive-errors))
                    (ecard-sync--log-error heading err line)
                    (when (>= consecutive-errors ecard-sync-error-budget)
                      (setq aborted 'budget))))))))
         nil 'file)))
    (let ((settled (ecard-sync--settle-gone gone aborted)))
      (list :synced count :errors errors :skipped skipped
            :excluded excluded :unchanged unchanged :created created
            :remote-changed remote :local-changed local
            :deleted-here (car settled) :gone-kept (cdr settled)
            :aborted aborted))))

(defun ecard-sync--not-synced (status)
  "Return what STATUS, the outcome of a sync, counts as not synced.
The value is a list of strings, one for each reason that applies.
The headings left out by `ecard-sync-exclude-tag' are not among them,
and neither are the groups on the server."
  (delq nil
        (mapcar
         (lambda (cell)
           (let ((count (or (plist-get status (car cell)) 0)))
             (and (> count 0) (format "%d %s" count (cdr cell)))))
         '((:errors . "failed")
           (:skipped . "not taken for contacts")
           (:gone-kept . "kept though the card is gone")
           (:undeleted . "cards kept though the entry is gone")
           (:named . "cards whose name another heading has")
           (:cards-skipped . "cards without a UID or a name")))))

(defun ecard-sync--summary (status)
  "Return the short line that tells STATUS, the outcome of a sync.
It reads \"1408 entries: U-1396 N-0/1 D-0/0 C-7/10\": the entries
synced, those unchanged, the new ones up and down, the deleted ones
up and down, and those changed here and on the server.  \"F-3\"
follows when three entries failed, \"ABORTED\" comes first when the
sync stopped early, and \"*errors*\" comes last when the report
buffer tells of something that was not synced."
  (let ((n (lambda (key) (or (plist-get status key) 0))))
    (concat
     (if (plist-get status :aborted) "ABORTED " "")
     (format "%d entries: U-%d N-%d/%d D-%d/%d C-%d/%d"
             (funcall n :synced) (funcall n :unchanged)
             (funcall n :created) (funcall n :pulled)
             (funcall n :deleted-there) (funcall n :deleted-here)
             (funcall n :local-changed) (funcall n :remote-changed))
     (if (> (funcall n :errors) 0) (format " F-%d" (funcall n :errors)) "")
     (if (ecard-sync--not-synced status) " *errors*" ""))))

(defun ecard-sync--description (status)
  "Return the lines that tell STATUS, the outcome of a sync, at length.
They head what the sync logged: what was done, why it stopped if it
stopped early, and how many were not synced for each reason."
  (let ((n (lambda (key) (or (plist-get status key) 0)))
        (left (ecard-sync--not-synced status)))
    (concat
     (format "Synced %d entries: %d unchanged; new %d up, %d down; deleted %d up, %d down; changed %d here, %d on server.\n"
             (funcall n :synced) (funcall n :unchanged)
             (funcall n :created) (funcall n :pulled)
             (funcall n :deleted-there) (funcall n :deleted-here)
             (funcall n :local-changed) (funcall n :remote-changed))
     (pcase (plist-get status :aborted)
       ('nil "")
       ('fatal "Stopped early: fatal server error.\n")
       ('budget (format "Stopped early: %d consecutive errors.\n"
                        ecard-sync-error-budget))
       (why (format "Stopped early: %s.\n" why)))
     (if left
         (concat "Not synced:\n"
                 (mapconcat (lambda (line) (concat "  " line "\n")) left ""))
       ""))))

(defun ecard-sync--finish (status)
  "Tell STATUS, the outcome of a sync, and show what was logged.
The echo area gets the short line.  When something was not synced,
the description of the sync is put at the head of what it logged,
and the log buffer is shown.  Return STATUS with the number of lines
logged about single headings and cards added as :logged."
  (when (ecard-sync--not-synced status)
    (with-current-buffer (get-buffer-create ecard-sync--error-log-buffer-name)
      (save-excursion
        (goto-char (point-max))
        (if (and ecard-sync--log-header (> ecard-sync--log-lines 0)
                 (search-backward (concat ecard-sync--log-header "\n") nil t))
            (forward-line 1)
          (when ecard-sync--log-header
            (insert ecard-sync--log-header "\n")))
        (insert (ecard-sync--description status))))
    (unless noninteractive
      (display-buffer ecard-sync--error-log-buffer-name)))
  (message "%s" (ecard-sync--summary status))
  (append status (list :logged ecard-sync--log-lines)))

(defun ecard-sync--run-header ()
  "Return the line that heads the log of a sync of the current buffer."
  (format "== Sync of %s at %s =="
          (or buffer-file-name (buffer-name))
          (format-time-string "%Y-%m-%d %H:%M:%S")))

;;;###autoload
(defun ecard-sync-all-entries ()
  "Synchronize all org-contacts entries in current buffer.

Uses `org-map-entries' so that each call to `ecard-sync-entry' (which
rewrites the heading and inserts properties) does not interact with the
caller's iteration cursor.  Filters headings via
`ecard-sync--entry-is-contact-p' so we do not turn an unrelated
`* Meeting notes' heading into a vCard (H-SYNC-5).

Every heading that is not synced gets a line in `*ecard-sync errors*':
its text and line, why it was not synced, and what to change.  That
covers a heading that is not taken for a contact, one whose sync
failed, and one whose card is gone from the server and that was
kept.  The buffer is shown at the end when it got such lines.  A
heading left out by `ecard-sync-exclude-tag' is no part of the sync
and gets no line.  The loop aborts immediately on a
fatal server condition (401, 403, 5xx) instead of issuing the same
broken request once per heading (H-SYNC-6).

An entry that was synced before and whose card is gone is deleted,
as `ecard-sync-deletions' allows.

Return a plist of numbers: :synced, the entries synced, of which
:unchanged on both sides, :created on the server, :remote-changed,
:local-changed; :deleted-here and :gone-kept for the entries whose
card is gone; :errors, :skipped (not taken for a contact),
:excluded (left out on purpose, and not reported), and :logged.  :aborted is nil when the walk reached the
end."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  ;; Install the multibyte-request fix once for the whole loop so we
  ;; pay the advice-add/remove cost a single time and so a `quit' from
  ;; the user mid-loop still tears it down via `unwind-protect'
  ;; (H-SYNC-1).
  (let ((ecard-sync--log-lines 0)
        (ecard-sync--log-header (ecard-sync--run-header)))
    (ecard-sync--finish
     (ecard-sync--with-url-fix (ecard-sync--walk)))))

;;; Pulling contacts that only the server has

(defun ecard-sync--group-card-p (vc text)
  "Return non-nil when ecard VC, with vCard text TEXT, is a group.
A group is a list of members, not a contact: KIND:group, or what
Apple Contacts writes in its place."
  (or (let ((kind (ecard-get-property-value vc 'kind)))
        (and (stringp kind) (string= (downcase kind) "group")))
      (and text
           (let ((case-fold-search t))
             (string-match-p
              "^X-ADDRESSBOOKSERVER-KIND[;:][^\n]*group" text)))))

(defun ecard-sync--local-index ()
  "Return what the contacts of the current buffer are known by.
The value is a cons (IDS . NAMES) of two hash tables: the :ID: of
every heading, and the lower-case text of every heading."
  (let ((ids (make-hash-table :test #'equal))
        (names (make-hash-table :test #'equal)))
    ;; Not the scope `file': that visits nothing in a buffer without one.
    (save-excursion
      (save-restriction
        (widen)
        (org-map-entries
         (lambda ()
           (let ((id (org-entry-get (point) "ID")))
             (when (and id (not (string-blank-p id)))
               (puthash (string-trim id) t ids)))
           (puthash (downcase (string-trim (org-get-heading t t t t)))
                    t names)))))
    (cons ids names)))

(defun ecard-sync--insert-entry (resource vc)
  "Append an entry for RESOURCE, whose ecard is VC, to the current buffer.
The entry is marked as synced, with the server's values as its record."
  (let* ((text (oref resource ecard-data))
         (text (and text (not (string-blank-p text)) text))
         (mapped (if text (ecard-sync--text-ecard text) vc))
         (fn (string-trim
              (replace-regexp-in-string
               "[ \t\n\r]+" " " (ecard-get-property-value vc 'fn)))))
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "* " fn "\n")
    (forward-line -1)
    (ecard-sync--set-property "ID" (ecard-get-property-value vc 'uid))
    (ecard-sync-ecard-to-org mapped)
    (org-back-to-heading t)
    (ecard-sync--set-property "SYNCED" (format-time-string "[%Y-%m-%d %a %H:%M]"))
    (ecard-sync--set-property ecard-sync-base-property
			      (ecard-sync--format-base (ecard-sync--base-of mapped)))))

(defun ecard-sync--record-file (addressbook)
  "Return the file that records what this buffer and ADDRESSBOOK both hold.
Nil when no record is kept; see `ecard-sync-state-directory'."
  (and ecard-sync-state-directory buffer-file-name
       (expand-file-name
        (concat (sha1 (concat (file-truename buffer-file-name) "\n"
                              (oref addressbook url)))
                ".eld")
        ecard-sync-state-directory)))

(defun ecard-sync--read-record (file)
  "Return the UIDs recorded in FILE as a hash table, or nil without a record."
  (when (and file (file-readable-p file))
    (let ((uids (condition-case nil
                    (with-temp-buffer
                      (insert-file-contents file)
                      (read (current-buffer)))
                  (error nil)))
          (table (make-hash-table :test #'equal)))
      (when (listp uids)
        (dolist (uid uids)
          (when (stringp uid)
            (puthash uid t table))))
      table)))

(defun ecard-sync--write-record (file addressbook kept)
  "Record in FILE the UIDs that this buffer and ADDRESSBOOK both hold.
KEPT lists more UIDs to record: those of cards whose entry is gone
and that were not deleted, so that the next sync asks again."
  (when file
    (let ((ids (car (ecard-sync--local-index)))
          (uids (copy-sequence kept)))
      (dolist (entry (ecard-sync--ensure-resources addressbook))
        (let ((uid (and (cdr entry)
                        (ecard-get-property-value (cdr entry) 'uid))))
          (when (and (stringp uid) (gethash (string-trim uid) ids))
            (push (string-trim uid) uids))))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (let ((print-length nil) (print-level nil))
          (prin1 (sort (delete-dups uids) #'string<) (current-buffer)))
        (insert "\n")))))

(defun ecard-sync--delete-cards (addressbook dropped)
  "Delete from ADDRESSBOOK the cards in DROPPED, whose entries are gone.
DROPPED is a list of (RESOURCE . ECARD).  A card is deleted when
`ecard-sync-deletions' allows it, and none is when there are more
than `ecard-sync-deletion-limit'.  Each card that stays is logged.
Return (DELETED . KEPT): a number, and the UIDs of the cards kept."
  (let ((deleted 0) (kept nil)
        (many (> (length dropped) ecard-sync-deletion-limit)))
    (dolist (entry dropped)
      (let* ((resource (car entry))
             (uid (string-trim (ecard-get-property-value (cdr entry) 'uid)))
             (fn (string-trim (ecard-get-property-value (cdr entry) 'fn)))
             (why nil))
        (if (and (not many)
                 (ecard-sync--confirm-deletion
                  (format "The entry of \"%s\" is gone from this buffer.  Delete its card from the server? "
                          fn)))
            (condition-case err
                (progn
                  (ecard-carddav-delete-resource
                   addressbook (oref resource url) (oref resource etag))
                  (when (consp ecard-sync--resource-cache)
                    (setq ecard-sync--resource-cache
                          (delq entry ecard-sync--resource-cache)))
                  (setq deleted (1+ deleted)))
              (ecard-carddav-error
               (push uid kept)
               (ecard-sync--log-error fn err)))
          (setq why (if many
                        (format "its entry is gone from this buffer, as with %d cards in all, more than `ecard-sync-deletion-limit'; none was deleted"
                                (length dropped))
                      "its entry is gone from this buffer; the card was kept"))
          (push uid kept)
          (ecard-sync--log
           fn nil 'entry-gone why
           "delete the card on the server, or run `ecard-sync-pull-new' to bring the contact back"))))
    (cons deleted (nreverse kept))))

(defun ecard-sync--pull-new (&optional known)
  "Add an entry for each contact that only the server has.
KNOWN, if given, is a hash table of the UIDs that both sides held at
the last sync: a card with such a UID and no heading was deleted
here, and is deleted from the server as `ecard-sync-deletions' allows
instead of being added again.

Return a list (ADDED NAMED SKIPPED DELETED KEPT): the entries added,
the cards left out because a heading of that name exists without the
card's UID, the cards left out for want of a UID or a name (groups
are not counted), the cards deleted, and the UIDs of the cards that were kept
though their entry is gone.  Uses the resources that are cached, if
any."
  (let* ((addressbook (ecard-sync--get-addressbook))
         (entries (ecard-sync--ensure-resources addressbook))
         (index (ecard-sync--local-index))
         (added 0) (named nil) (skipped 0) (dropped nil))
    (save-excursion
      (save-restriction
        (widen)
        (dolist (entry entries)
          (let* ((resource (car entry))
                 (vc (cdr entry))
                 (uid (and vc (ecard-get-property-value vc 'uid)))
                 (fn (and vc (ecard-get-property-value vc 'fn))))
            (cond
             ;; A group is no contact: it is no part of the sync, and
             ;; is neither counted nor reported.
             ((and vc (ecard-sync--group-card-p vc (oref resource ecard-data))))
             ((or (null vc)
                  (not (stringp uid)) (string-blank-p uid)
                  (not (stringp fn)) (string-blank-p fn))
              (setq skipped (1+ skipped))
              (ecard-sync--log
               (format "card %s" (oref resource url)) nil 'card-skipped
               (cond ((null vc) "the card could not be read")
                     ((or (not (stringp uid)) (string-blank-p uid))
                      "the card has no UID")
                     (t "the card has no name (FN)"))
               "correct the card on the server"))
             ((gethash (string-trim uid) (car index)))
             ((and known (gethash (string-trim uid) known))
              (push entry dropped))
             ;; A heading of this name that is not linked to the card:
             ;; `ecard-sync-entry' on it asks whether they are the same.
             ((gethash (downcase (string-trim fn)) (cdr index))
              (push (string-trim fn) named)
              (ecard-sync--log
               (string-trim fn) nil 'name-taken
               (format "the card with UID %s was not added: a heading has its name with another :ID:"
                       (string-trim uid))
               "run `ecard-sync-entry' on that heading to link the two"))
             (t
              (ecard-sync--insert-entry resource vc)
              (puthash (string-trim uid) t (car index))
              (puthash (downcase (string-trim fn)) t (cdr index))
              (setq added (1+ added))))))))
    (let ((gone (ecard-sync--delete-cards addressbook (nreverse dropped))))
      (list added (nreverse named) skipped (car gone) (cdr gone)))))

(defun ecard-sync--report-pull (result)
  "Return a sentence that tells RESULT of `ecard-sync--pull-new'."
  (concat
   (format "Pulled %d new contact%s" (nth 0 result)
           (if (= (nth 0 result) 1) "" "s"))
   (and (nth 1 result)
        (format "; %d left for `ecard-sync-entry', a heading has the name: %s"
                (length (nth 1 result))
                (mapconcat #'identity (nth 1 result) ", ")))
   (and (> (nth 2 result) 0)
        (format "; %d skipped (no UID or name)" (nth 2 result)))))

;;;###autoload
(defun ecard-sync-pull-new ()
  "Add an entry for each contact on the server that this buffer lacks.
A card is taken to be here already when a heading has its UID as
:ID:.  A card whose name is that of a heading with another :ID: is
not added but named in the message: run `ecard-sync-entry' on that
heading to link the two.  Cards without a UID or a name are skipped
and reported.  Groups are no contacts: they are left out without a
word.

New entries go to the end of the buffer, at the top level, marked as
synced.  Nothing is sent to the server, and no existing entry is
changed.  A contact whose entry was deleted here comes back: it is
`ecard-sync-buffer' that carries deletions over.  Return the number
of entries added."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  (setq ecard-sync--resource-cache nil)
  (let* ((ecard-sync--log-lines 0)
         (ecard-sync--log-header (ecard-sync--run-header))
         (result (ecard-sync--with-url-fix (ecard-sync--pull-new))))
    (message "%s" (ecard-sync--report-pull result))
    (car result)))

;;;###autoload
(defun ecard-sync-buffer ()
  "Synchronize the current buffer with the server, in both directions.
First every contact here is merged with its card, as
`ecard-sync-all-entries' does, creating the cards that the server
lacks.  Then, unless that stopped on errors, an entry is added for
each contact that only the server has, as `ecard-sync-pull-new' does.

Deletions are carried over as `ecard-sync-deletions' allows.  An
entry whose card is gone from the server is deleted.  A card whose
entry is gone from this buffer is deleted from the server; that
needs the record kept in `ecard-sync-state-directory', so it works
from the second sync of a file on.

Return the plist of `ecard-sync-all-entries', with :pulled,
:deleted-there, :undeleted, :named and :cards-skipped added."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in org-mode buffer"))
  (setq ecard-sync--resource-cache nil)
  (let ((ecard-sync--log-lines 0)
        (ecard-sync--log-header (ecard-sync--run-header)))
    (ecard-sync--finish
     (ecard-sync--with-url-fix
      (let ((status (ecard-sync--walk)))
        (if (plist-get status :aborted)
            status
          (let* ((addressbook (ecard-sync--get-addressbook))
                 (file (ecard-sync--record-file addressbook))
                 (result (ecard-sync--pull-new
                          (ecard-sync--read-record file))))
            (ecard-sync--write-record file addressbook (nth 4 result))
            (append status
                    (list :pulled (nth 0 result)
                          :named (length (nth 1 result))
                          :cards-skipped (nth 2 result)
                          :deleted-there (nth 3 result)
                          :undeleted (length (nth 4 result)))))))))))

(provide 'ecard-sync)
;;; ecard-sync.el ends here
