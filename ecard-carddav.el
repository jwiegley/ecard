;;; ecard-carddav.el --- CardDAV protocol implementation -*- lexical-binding: t; -*-

;; Copyright (C) 2025 John Wiegley

;; Author: John Wiegley <johnw@gnu.org>
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: comm, data, carddav, ecard
;; URL: https://github.com/jwiegley/dot-emacs

;;; Commentary:

;; Complete CardDAV (RFC 6352) protocol implementation for Emacs.
;;
;; This module provides:
;; - Service discovery via .well-known/carddav
;; - Address book discovery and listing
;; - Full CRUD operations on vCard resources
;; - addressbook-query REPORT support
;; - addressbook-multiget REPORT support
;; - sync-collection REPORT for incremental sync
;; - ETag-based concurrency control
;; - Sync-token support
;; - Async operations to avoid blocking
;;
;; Example usage:
;;
;;   ;; Connect to CardDAV server with static auth
;;   (setq server (ecard-carddav-server-create
;;                 :url "https://carddav.example.com"
;;                 :auth (ecard-carddav-auth-basic-create
;;                        :username "user"
;;                        :password "secret")))
;;
;;   ;; Or use a function for dynamic auth (e.g., prompting user)
;;   (setq server (ecard-carddav-server-create
;;                 :url "https://carddav.example.com"
;;                 :auth (lambda ()
;;                         (ecard-carddav-auth-basic-create
;;                          :username (read-string "Username: ")
;;                          :password (read-passwd "Password: ")))))
;;
;;   ;; Discover address books. Returns list of address books and also updates
;;   ;; `addressbooks' slot of the server object.
;;   (ecard-carddav-discover-addressbooks server)
;;
;;   ;; List contacts in address book. Also updates `resources' slot of the
;;   ;; `addressbook' object.
;;   (ecard-carddav-list-resources addressbook)
;;
;;   ;; Get a contact resource. The string can should either be the `path' or
;;   ;; `url' field of a resource object. Updates the `ecard' slot of that
;;   ;; resource with the ecard object, and also the `ecard-data' slot with
;;   ;; the vCard string.
;;   (setq resource
;;         (ecard-carddav-get-resource addressbook "/contacts/john.vcf"))
;;   (oref resource ecard)                ;; this is the ecard object
;;
;;   ;; Create/update contact from the given ecard object.
;;   (ecard-carddav-put-ecard addressbook "/contacts/jane.vcf" ecard-obj)
;;
;;   ;; Delete contact. Note that this does not delete any associated resource
;;   ;; from the addressbook object, because it is not necessary that you have
;;   ;; populated the list of resources before using this function.
;;   (ecard-carddav-delete-resource addressbook "/contacts/old.vcf")

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'url)
(require 'url-http)
(require 'dom)
(require 'xml)
(require 'ecard)
(require 'ecard-compat)
(require 'ecard-carddav-auth)

;; Declare dynamic variables we bind via `let' so the byte-compiler
;; under lexical-binding does not flag them as unused lexicals.
(defvar gnutls-verify-error)
(defvar network-security-level)

;;; Custom group

(defgroup ecard-carddav nil
  "CardDAV protocol implementation."
  :group 'ecard
  :prefix "ecard-carddav-")

(defcustom ecard-carddav-timeout 30
  "Timeout in seconds for CardDAV HTTP requests."
  :type 'integer
  :group 'ecard-carddav)

(defcustom ecard-carddav-max-retries 3
  "Maximum number of retries for failed requests."
  :type 'integer
  :group 'ecard-carddav)

(defcustom ecard-carddav-retry-delay 1.0
  "Initial retry delay in seconds (exponential backoff)."
  :type 'float
  :group 'ecard-carddav)

(defcustom ecard-carddav-user-agent "Emacs vCard-CardDAV/1.0"
  "User-Agent string for CardDAV requests."
  :type 'string
  :group 'ecard-carddav)

(defcustom ecard-carddav-allow-insecure nil
  "If non-nil, allow CardDAV requests over plaintext `http://'.

By default this package refuses any request to a non-HTTPS URL,
because Basic Auth credentials would otherwise be sent in cleartext
where any passive observer could collect them.  Setting this option
to a non-nil value reverts to the legacy permissive behavior, which
is appropriate ONLY for testing against a local mock server or a
trusted intra-machine fixture (e.g. `http://127.0.0.1:8080') and
NEVER for credentialed traffic over a real network.

The mock test fixture installs an URL-handler that bypasses the
HTTP transport entirely, so allowing `http' here does not weaken
production security."
  :type 'boolean
  :group 'ecard-carddav)

(defcustom ecard-carddav-servers nil
  "List of CardDAV server configurations.

Each element can be either:

1. A plist with keys:
   :name STRING - Display name for the server
   :url STRING - Base URL of CardDAV server
   :username STRING - Username for authentication
   :password STRING - Password for authentication

2. An ecard-carddav-server object (created with ecard-carddav-server-create)

Both formats are supported and can be mixed in the same list.

Examples:

  ;; Plist format (simple)
  (setq ecard-carddav-servers
        \\='((:name \"FastMail\"
           :url \"https://carddav.fastmail.com\"
           :username \"user@fastmail.com\"
           :password \"secret\")))

  ;; Server object format (flexible)
  (setq ecard-carddav-servers
        (list (ecard-carddav-server-create
               :url \"https://carddav.fastmail.com\"
               :auth (ecard-carddav-auth-basic-create
                      :username \"user@fastmail.com\"
                      :password \"secret\"))))

  ;; Mixed format
  (setq ecard-carddav-servers
        (list \\='(:name \"FastMail\" :url \"...\" :username \"...\" :password \"...\")
              (ecard-carddav-server-create :url \"...\" :auth ...)))"
  :type '(repeat (choice
                  (plist :tag "Plist Configuration"
                         :key-type (choice (const :name)
                                           (const :url)
                                           (const :username)
                                           (const :password))
                         :value-type string)
                  (object :tag "Server Object" ecard-carddav-server)))
  :group 'ecard-carddav)

;;; Error conditions

(define-error 'ecard-carddav-error "CardDAV error")
(define-error 'ecard-carddav-http-error "CardDAV HTTP error" 'ecard-carddav-error)
(define-error 'ecard-carddav-xml-error "CardDAV XML error" 'ecard-carddav-error)
(define-error 'ecard-carddav-conflict-error "CardDAV conflict error" 'ecard-carddav-error)
(define-error 'ecard-carddav-not-found-error "CardDAV not found error" 'ecard-carddav-error)

;;; EIEIO Classes

(defclass ecard-carddav-server ()
          ((url
            :initarg :url
            :initform nil
            :type (or null string)
            :documentation "Base URL of CardDAV server (e.g., https://example.com).")
           (auth
            :initarg :auth
            :initform nil
            :type (or null ecard-carddav-auth function)
            :documentation "Authentication credentials object or function that returns one.
If a function, it will be called with no arguments whenever authentication
is needed, allowing for dynamic credential retrieval (e.g., from auth-source,
password managers, or OAuth token refresh).")
           (version
            :initarg :version
            :initform "4.0"
            :type string
            :documentation "vCard version to use for this server (\"3.0\" or \"4.0\").
Default is \"4.0\". Set to \"3.0\" for servers that only support vCard 3.0
like Radicale. This can be overridden per-addressbook.")
           (principal-url
            :initarg :principal-url
            :initform nil
            :type (or null string)
            :documentation "Principal URL discovered from server.")
           (addressbook-home-url
            :initarg :addressbook-home-url
            :initform nil
            :type (or null string)
            :documentation "Address book home URL for this principal.")
           (addressbooks
            :initarg :addressbooks
            :initform nil
            :type list
            :documentation "List of addressbook objects on this server."))
          "Represents a CardDAV server connection.")

;;;###autoload
(defun ecard-carddav-server-create (&rest args)
  "Create CardDAV server connection from ARGS.

ARGS is a plist with keys:
  :url STRING - Base URL of CardDAV server (required)
  :auth AUTH-OBJ-OR-FUNCTION - Authentication object or function (required)

The :auth parameter can be either:
  - An ecard-carddav-auth object (created with ecard-carddav-auth-*-create)
  - A function that returns an ecard-carddav-auth object when called

Using a function allows for dynamic credential retrieval, such as:
  - Fetching from auth-source
  - OAuth token refresh
  - Password manager integration
  - Prompting user for credentials

Examples:
  ;; Static auth object
  (ecard-carddav-server-create
   :url \"https://carddav.example.com\"
   :auth (ecard-carddav-auth-basic-create
          :username \"user\"
          :password \"secret\"))

  ;; Dynamic auth function
  (ecard-carddav-server-create
   :url \"https://carddav.example.com\"
   :auth (lambda ()
           (ecard-carddav-auth-basic-create
            :username (read-string \"Username: \")
            :password (read-passwd \"Password: \"))))"
  (let ((url (plist-get args :url))
        (auth (plist-get args :auth)))
    (unless url
      (signal 'ecard-carddav-error '("Server URL required")))
    (unless auth
      (signal 'ecard-carddav-error '("Authentication required")))
    ;; Validate auth - if it's a function, call it once to validate
    (let ((auth-obj (if (functionp auth) (funcall auth) auth)))
      (ecard-carddav-auth-ensure-valid auth-obj))
    (apply #'ecard-carddav-server args)))

(defclass ecard-carddav-addressbook ()
          ((server
            :initarg :server
            :initform nil
            :type (or null ecard-carddav-server)
            :documentation "Reference to parent server object.")
           (url
            :initarg :url
            :initform nil
            :type (or null string)
            :documentation "Full URL to this address book resource.")
           (version
            :initarg :version
            :initform nil
            :type (or null string)
            :documentation "vCard version to use for this addressbook (\"3.0\" or \"4.0\").
If nil, inherits from server's version. Allows per-addressbook version control.")
           (display-name
            :initarg :display-name
            :initform nil
            :type (or null string)
            :documentation "Human-readable name for this address book.")
           (description
            :initarg :description
            :initform nil
            :type (or null string)
            :documentation "Description of this address book.")
           (ctag
            :initarg :ctag
            :initform nil
            :type (or null string)
            :documentation "Current CTag (change tag) for this address book.")
           (sync-token
            :initarg :sync-token
            :initform nil
            :type (or null string)
            :documentation "Current sync-token for incremental sync.")
           (resources
            :initarg :resources
            :initform nil
            :type list
            :documentation "List of resource objects in this address book."))
          "Represents a CardDAV address book collection.")

(defclass ecard-carddav-resource ()
          ((addressbook
            :initarg :addressbook
            :initform nil
            :type (or null ecard-carddav-addressbook)
            :documentation "Reference to parent address book object.")
           (url
            :initarg :url
            :initform nil
            :type (or null string)
            :documentation "Full URL to this vCard resource.")
           (path
            :initarg :path
            :initform nil
            :type (or null string)
            :documentation "Path component of URL (relative to addressbook).")
           (etag
            :initarg :etag
            :initform nil
            :type (or null string)
            :documentation "ETag for concurrency control.")
           (ecard
            :initarg :ecard
            :initform nil
            ;; Note: :type removed because ecard is now a cl-defstruct, not an EIEIO class
            ;; EIEIO type checking doesn't work with structs
            :documentation "Parsed ecard object (nil if not yet fetched).")
           (ecard-data
            :initarg :ecard-data
            :initform nil
            :type (or null string)
            :documentation "Raw vCard text data.")
           (line-endings
            :initarg :line-endings
            :initform 'crlf
            :type symbol
            :documentation "Line ending style of original data: `crlf' or `lf'."))
          "Represents a vCard resource in a CardDAV address book.")

;;; XML namespace constants

(defconst ecard-carddav-ns-dav "DAV:"
  "WebDAV namespace URI.")

(defconst ecard-carddav-ns-carddav "urn:ietf:params:xml:ns:carddav"
  "CardDAV namespace URI.")

(defconst ecard-carddav-ns-cs "http://calendarserver.org/ns/"
  "CalendarServer namespace URI.")

;;; Helper functions

(defcustom ecard-carddav-auth-cache-ttl 600
  "Time in seconds to cache resolved authentication objects.
H-CARDDAV-4: when `:auth' on a server is a function (e.g. one that
calls `read-passwd' or `auth-source-search'), every HTTP request
used to invoke it fresh.  An interactive password prompt would then
fire on every PROPFIND/PUT/REPORT during a sync, and an `auth-source'
query would re-decrypt `~/.authinfo.gpg' dozens of times in a row.
We now memoize the result for this many seconds; bumping it lower
gives more frequent re-reads (useful if the underlying credential
rotates), bumping it higher keeps prompts rarer.  Set to 0 to
disable caching entirely."
  :type 'integer
  :group 'ecard-carddav)

;; Per-server cache of resolved auth objects.  Keys are the live
;; server objects (eq-comparable); values are (auth-obj . expiry-ts).
;; Stored in a weak-keys hash so server objects can be GC'd.
(defvar ecard-carddav--auth-cache
  (make-hash-table :test 'eq :weakness 'key)
  "Memoization table for `ecard-carddav--get-auth'.")

(defun ecard-carddav--auth-cache-clear (&optional server)
  "Drop the cached auth resolution for SERVER, or all servers if SERVER nil.
Useful when a refresh failure has left a stale token in the cache; the
auth-refresh path calls this so the next request re-resolves."
  (if server
      (remhash server ecard-carddav--auth-cache)
    (clrhash ecard-carddav--auth-cache)))

(defun ecard-carddav--get-auth (server)
  "Get authentication object from SERVER, resolving functions if needed.
If the :auth slot contains a function, call it to get the auth object;
the result is memoized for `ecard-carddav-auth-cache-ttl' seconds (per
SERVER) so a single sync run does not re-prompt the user or re-query
auth-source on every request.  Otherwise, return the auth object
directly without caching."
  (let ((auth (oref server auth)))
    (cond
     ((not (functionp auth))
      auth)
     ((<= ecard-carddav-auth-cache-ttl 0)
      (funcall auth))
     (t
      (let* ((entry (gethash server ecard-carddav--auth-cache))
             (cached (car-safe entry))
             (expiry (cdr-safe entry))
             (now (float-time)))
        (if (and cached expiry (< now expiry))
            cached
          (let ((fresh (funcall auth)))
            (puthash server
                     (cons fresh (+ now ecard-carddav-auth-cache-ttl))
                     ecard-carddav--auth-cache)
            fresh)))))))

;;; XML generation helpers

(defun ecard-carddav--xml-to-string (xml)
  "Convert XML s-expression to string.
XML is in the format returned by `xml-parse-region'."
  (with-temp-buffer
    (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
    (xml-print (list xml))
    (buffer-string)))

(defun ecard-carddav--make-xml-element (name _namespace attrs &rest children)
  "Create XML element with NAME with ATTRS and CHILDREN.
NAMESPACE argument is ignored - use namespace prefixes in attrs instead.
Returns s-expression suitable for `xml-print'."
  (let ((tag (intern name)))
    (if children
        `(,tag ,attrs ,@children)
      `(,tag ,attrs))))

(defun ecard-carddav--dom-by-tag-qname (dom tag &optional namespace)
  "Find elements in DOM by TAG, handling both plain and QName symbols.
If NAMESPACE is provided, also searches for {NAMESPACE}TAG and C:TAG formats.
Returns list of matching nodes."
  (let* ((tag-str (if (symbolp tag) (symbol-name tag) tag))
         (plain-tag (intern tag-str))
         (qname-tag (when namespace
                      (intern (format "{%s}%s" namespace tag-str))))
         (prefix-tags (when namespace
                        (cond
                         ((string= namespace ecard-carddav-ns-carddav)
                          ;; Different servers use different prefixes: C: or CR:
                          (list (intern (concat "C:" tag-str))
                                (intern (concat "CR:" tag-str))))
                         ((string= namespace ecard-carddav-ns-cs)
                          (list (intern (concat "CS:" tag-str))))
                         ((string= namespace ecard-carddav-ns-dav)
                          ;; Some servers use D: prefix for DAV namespace
                          (list (intern (concat "D:" tag-str))))
                         (t nil)))))
    (append (dom-by-tag dom plain-tag)
            (when qname-tag
              (dom-by-tag dom qname-tag))
            (mapcan (lambda (ptag) (dom-by-tag dom ptag)) prefix-tags))))

(defun ecard-carddav--propfind-body (props)
  "Create PROPFIND request body requesting PROPS.
PROPS is list of (name . namespace) pairs."
  (with-temp-buffer
    (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
    (insert (format "<propfind xmlns=\"%s\" xmlns:C=\"%s\" xmlns:CS=\"%s\">\n"
                    ecard-carddav-ns-dav
                    ecard-carddav-ns-carddav
                    ecard-carddav-ns-cs))
    (insert "  <prop>\n")
    (dolist (prop props)
      (let ((name (car prop))
            (ns (cdr prop)))
        (cond
         ((string= ns ecard-carddav-ns-carddav)
          (insert (format "    <C:%s/>\n" name)))
         ((string= ns ecard-carddav-ns-cs)
          (insert (format "    <CS:%s/>\n" name)))
         (t
          (insert (format "    <%s/>\n" name))))))
    (insert "  </prop>\n")
    (insert "</propfind>\n")
    (buffer-string)))

;;; HTTP request helpers

(defun ecard-carddav--parse-xml-response (buffer)
  "Parse XML from BUFFER.
Decodes the response body from UTF-8 before parsing so that
non-ASCII vCard data (embedded in XML text nodes) becomes proper
Emacs multibyte strings.
Returns parsed XML s-expression or signals error."
  (with-current-buffer buffer
    (goto-char (point-min))
    ;; Skip HTTP headers
    (when (re-search-forward "\r?\n\r?\n" nil t)
      (let* ((body-bytes (buffer-substring-no-properties (point) (point-max)))
             ;; Decode UTF-8 bytes to a multibyte string.
             ;; We use decode-coding-string rather than decode-coding-region
             ;; because url-retrieve returns a unibyte buffer, and
             ;; decode-coding-region is a no-op on unibyte buffers.
             (decoded (decode-coding-string body-bytes 'utf-8)))
        (condition-case err
            (with-temp-buffer
              (insert decoded)
              (car (xml-parse-region (point-min) (point-max))))
          (error
           (signal 'ecard-carddav-xml-error
                   (list "Failed to parse XML response" err))))))))

(defun ecard-carddav--get-http-status (buffer)
  "Extract HTTP status code from BUFFER.
Returns integer status code or nil."
  (with-current-buffer buffer
    (goto-char (point-min))
    (when (re-search-forward "^HTTP/[0-9.]+ \\([0-9]+\\)" nil t)
      (string-to-number (match-string 1)))))

(defun ecard-carddav--get-http-header (buffer header-name)
  "Extract HTTP header HEADER-NAME from BUFFER.
Returns header value or nil.
Header lookup is case-insensitive per RFC 7230 §3.2."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((case-fold-search t))
      (when (re-search-forward
             (format "^%s: \\([^\r\n]*\\)" (regexp-quote header-name))
             nil t)
        (match-string 1)))))

(defun ecard-carddav--normalize-etag (etag)
  "Strip surrounding quotes and an optional `W/' weak prefix from ETAG.
Returns the bare opaque value used for comparison.  RFC 7232 §2.3 defines
ETags as either a strong form `\"opaque\"' or a weak form `W/\"opaque\"';
servers and proxies vary between the two for a single resource, and naive
trimming would leave the `W/' prefix in place and break later If-Match
comparisons.  Returns nil for nil input."
  (when etag
    (let ((trimmed (string-trim etag)))
      (when (string-match "\\`W/" trimmed)
        (setq trimmed (substring trimmed 2)))
      (string-trim trimmed "\"" "\""))))

(defun ecard-carddav--assert-secure-url (url)
  "Refuse plaintext URLs unless `ecard-carddav-allow-insecure' is set.

The mock test fixture installs an URL-handler that bypasses the real
HTTP transport, so an `http://' URL routed through it is fine; we
detect that via the `ecard-carddav-mock--active-server' dynamic
variable that the mock binds while installed.  All other
non-`https' URLs signal `ecard-carddav-http-error' before any
credential is constructed, so a misconfigured server cannot exfil a
Basic-Auth header in cleartext."
  (when (and url (not (string-prefix-p "https:" url)))
    (let ((mock-active (and (boundp 'ecard-carddav-mock--active-server)
                            ecard-carddav-mock--active-server)))
      (unless (or ecard-carddav-allow-insecure mock-active)
        (signal 'ecard-carddav-http-error
                (list "Refusing plaintext request: \
set `ecard-carddav-allow-insecure' to override (NOT recommended for credentialed traffic)"
                      url))))))

(defun ecard-carddav--request (method url auth &optional body content-type headers)
  "Make HTTP request with METHOD to URL using AUTH.
BODY is optional request body string.
CONTENT-TYPE is optional Content-Type header.
HEADERS is optional alist of additional headers.
Returns response buffer.

The request honors `ecard-carddav-timeout' via the dedicated TIMEOUT
argument of `url-retrieve-synchronously'; we previously also wrapped
the call in `with-timeout', but that arrangement could leak the
` *http*' work buffer when the outer timer fired before the inner
HTTP machinery returned control (H-CARDDAV-9): the timer signaled an
error, the staked-out buffer-pointer was never installed, and the
buffer accumulated forever in `(buffer-list)'.  Now we let url.el's
own timeout do the cancelling, then run a defensive sweep in
`unwind-protect' that kills any ` *http*' buffer pointing at our URL
that nobody else still has a handle to.  This keeps the success path
identical to before -- the returned buffer survives because the
caller's `unwind-protect' kills it when it is done -- while ensuring
no work buffer survives a timeout, network error, or signal.

H-CARDDAV-6: any caller who enables `url-debug' or sets
`debug-on-error' to t will see the Basic-Auth header dumped into
*Messages*, *URL-DEBUG*, and the backtrace buffer because url.el
serializes outgoing headers in plain text before they are sent.  We
cannot fully suppress that without monkey-patching url.el, but we
DO refuse to construct the Authorization header at all if
`url-debug' is currently non-nil -- the request fails loudly with
`ecard-carddav-http-error' rather than silently leaking the
credential.  The user must disable url-debug to retry.

H-CARDDAV-7: `url-retrieve-synchronously' follows 3xx automatically
and `url.el' does NOT strip Authorization on cross-origin redirects.
A malicious server (or one with a misconfigured proxy) can return
`302 Location: http://attacker.example/' and our PROPFIND becomes a
credential exfiltration POST.  After retrieval we inspect
`url-current-object' on the response buffer and verify the (host,
port) tuple still matches the request URL; if it does not, we kill
the response buffer and signal `ecard-carddav-http-error' so the
caller cannot accidentally trust the response body.

The request is also guarded by `ecard-carddav--assert-secure-url'
(refuses plaintext) and runs with `gnutls-verify-error' bound to t
and `network-security-level' bound to `high', so a self-signed or
expired certificate causes a hard failure rather than a silent
warning even on Emacs builds where the global default is permissive."
  (when (and auth (boundp 'url-debug) url-debug)
    (signal 'ecard-carddav-http-error
            (list "Refusing to construct Authorization header while \
`url-debug' is enabled (would leak Basic credentials to *Messages* and \
*URL-DEBUG*).  Set `url-debug' to nil to retry."
                  url)))
  (ecard-carddav--assert-secure-url url)
  (let* ((url-request-method method)
         (url-request-extra-headers
          (append
           (list (cons "User-Agent" ecard-carddav-user-agent))
           (when auth
             (list (cons "Authorization" (ecard-carddav-auth-get-header auth))))
           (when content-type
             (list (cons "Content-Type" content-type)))
           headers))
         (url-request-data
          (when body
            (if (multibyte-string-p body)
                (encode-coding-string body 'utf-8)
              body)))
         (url-http-attempt-keepalives nil)
         (url-show-status nil)
         (url-request-noninteractive t)
         (gnutls-verify-error t)
         (network-security-level 'high)
         (response-buffer nil)
         (pre-buffers (buffer-list)))
    (unwind-protect
        (progn
          (setq response-buffer
                (url-retrieve-synchronously
                 url t nil ecard-carddav-timeout))
          (unless response-buffer
            (signal 'ecard-carddav-http-error
                    (list "Request timeout or transport failure" url)))
          ;; H-CARDDAV-7: cross-origin redirect check.  If url.el
          ;; followed a 3xx into a different host or scheme than the
          ;; one we asked for, we MUST treat the response as
          ;; untrusted because url.el will have re-sent our
          ;; Authorization header to whatever the redirect named.
          (when auth
            (let ((requested (url-generic-parse-url url))
                  (final (with-current-buffer response-buffer
                           (and (boundp 'url-current-object)
                                url-current-object))))
              (when (and final
                         (not (ecard-carddav--same-origin-p
                               requested final)))
                (kill-buffer response-buffer)
                (setq response-buffer nil)
                (signal 'ecard-carddav-http-error
                        (list "Refusing cross-origin redirect"
                              (format "%s://%s -> %s://%s"
                                      (url-type requested)
                                      (url-host requested)
                                      (url-type final)
                                      (url-host final))
                              url)))))
          response-buffer)
      ;; If we did not return a buffer (timeout/abort/signal), sweep
      ;; any new ` *http*' work buffer that url.el may have created
      ;; for this request so it does not linger.  We only kill
      ;; buffers that were not present when we entered the function
      ;; and are not the one we are about to return.
      (unless response-buffer
        (dolist (b (buffer-list))
          (when (and (not (memq b pre-buffers))
                     (string-match-p "\\` \\*http"
                                     (or (buffer-name b) "")))
            (ignore-errors (kill-buffer b))))))))

(defun ecard-carddav--same-origin-p (a b)
  "Return non-nil if URLs A and B share scheme, host, and effective port.
H-CARDDAV-7 helper.  Both arguments are objects from
`url-generic-parse-url'.  Two URLs are same-origin when their
`url-type' (case-insensitive), `url-host' (case-insensitive), and
effective port match.  An unspecified port is normalized to the
scheme default (443 for https, 80 for http).  This intentionally
treats `http' and `https' as different origins even when host and
port would otherwise look equivalent, because dropping TLS during
a redirect is itself an exfiltration risk."
  (let* ((a-type (downcase (or (url-type a) "")))
         (b-type (downcase (or (url-type b) "")))
         (a-host (downcase (or (url-host a) "")))
         (b-host (downcase (or (url-host b) "")))
         (default-port (cond ((string= a-type "https") 443)
                             ((string= a-type "http") 80)
                             (t nil)))
         (a-port (or (url-port a) default-port))
         (b-port (or (url-port b)
                     (cond ((string= b-type "https") 443)
                           ((string= b-type "http") 80)
                           (t nil)))))
    (and (string= a-type b-type)
         (string= a-host b-host)
         (equal a-port b-port))))

(defun ecard-carddav--request-with-retry (method url auth &optional body content-type headers)
  "Make HTTP request with automatic retry on failure.
Uses exponential backoff for 5xx; for 401 attempts a one-shot
auth refresh (H-SEC-4) before retrying so OAuth tokens that have
silently expired are renewed without forcing the user to reconnect.
Returns response buffer or signals `ecard-carddav-http-error'."
  (let ((retries 0)
        (delay ecard-carddav-retry-delay)
        (auth-refreshed nil)
        (buffer nil)
        (last-error nil))
    (while (and (< retries ecard-carddav-max-retries)
                (not buffer))
      (condition-case err
          (let* ((response-buffer (ecard-carddav--request
                                   method url auth body content-type headers))
                 (status (ecard-carddav--get-http-status response-buffer)))
            (cond
             ((and status (= status 401)
                   (not auth-refreshed)
                   auth
                   (fboundp 'ecard-carddav-auth-refresh))
              (kill-buffer response-buffer)
              (setq auth-refreshed t)
              (condition-case _err
                  (setq auth (ecard-carddav-auth-refresh auth))
                (ecard-carddav-auth-error
                 ;; Refresh failed -- treat as a hard 401, surface it.
                 (setq buffer nil)
                 (setq last-error (list 'http-error 401))
                 (setq retries ecard-carddav-max-retries)))
              (setq retries (1+ retries)))
             ((and status (>= status 500) (< status 600))
              (kill-buffer response-buffer)
              (setq last-error (list 'http-error status))
              (setq retries (1+ retries))
              (when (< retries ecard-carddav-max-retries)
                (sleep-for delay)
                (setq delay (* delay 2))))
             (t
              (setq buffer response-buffer))))
        (error
         (setq last-error err)
         (setq retries (1+ retries))
         (when (< retries ecard-carddav-max-retries)
           (sleep-for delay)
           (setq delay (* delay 2))))))
    (unless buffer
      (signal 'ecard-carddav-http-error
              (list "Request failed after retries" last-error)))
    buffer))

;;; Service discovery

(defun ecard-carddav-discover-principal (server)
  "Discover principal URL for SERVER.
Updates SERVER object with principal-url.
Returns SERVER.

Per RFC 6764 §6.5, /.well-known/carddav is a bootstrap pointer:
the server SHOULD respond to GET (or PROPFIND) on it with a 301
or 302 whose Location header names the actual CardDAV root, and
THEN the client PROPFINDs that resolved location for
`current-user-principal'.  Some real-world deployments (Google,
Apple iCloud, FastMail) hard-fail without this two-step --
PROPFIND directly against /.well-known/carddav returns 404 or
405 because the well-known path itself isn't a WebDAV resource.

This implementation now performs an initial PROPFIND against the
well-known URL, follows a 301/302 Location to the resolved root,
and PROPFINDs THAT for current-user-principal.  If
`principal-url' is already set on SERVER (caller pre-configured
it, e.g. from a stored discovery result), discovery is a no-op."
  (if (oref server principal-url)
      server
    (ecard-carddav--discover-principal-internal server)))

(defun ecard-carddav--discover-principal-internal (server)
  "Internal helper for `ecard-carddav-discover-principal'.
Implements the RFC 6764 two-step well-known/redirect dance."
  (let* ((url (oref server url))
         (auth (ecard-carddav--get-auth server))
         (well-known-url (concat url "/.well-known/carddav"))
         (probe (ecard-carddav--request-with-retry
                 "PROPFIND" well-known-url auth
                 (ecard-carddav--propfind-body
                  `(("current-user-principal" . ,ecard-carddav-ns-dav)))
                 "application/xml; charset=utf-8"
                 '(("Depth" . "0"))))
         (probe-status (ecard-carddav--get-http-status probe))
         (resolved-url nil))
    (unwind-protect
        (cond
         ;; 301/302 redirect: follow Location to resolved root, then
         ;; re-issue PROPFIND.
         ((and probe-status (memq probe-status '(301 302 307 308)))
          (let ((location (ecard-carddav--get-http-header probe "Location")))
            (when location
              (setq resolved-url
                    (if (string-prefix-p "http" location)
                        location
                      (ecard-carddav--resolve-url location url))))))
         ;; Already returned 207 directly -- some servers (the mock,
         ;; Radicale) skip the redirect dance and answer the PROPFIND
         ;; on /.well-known/carddav itself.  Use that response.
         ((and probe-status (= probe-status 207))
          (let ((xml (ecard-carddav--parse-xml-response probe)))
            (when xml
              (let ((principal (ecard-carddav--extract-principal-url xml url)))
                (oset server principal-url principal))))))
      (kill-buffer probe))

    ;; Second PROPFIND against the resolved root (only if we
    ;; followed a redirect AND we haven't already set principal-url
    ;; from a direct 207 above).
    (when (and resolved-url (not (oref server principal-url)))
      (let ((buffer (ecard-carddav--request-with-retry
                     "PROPFIND" resolved-url auth
                     (ecard-carddav--propfind-body
                      `(("current-user-principal" . ,ecard-carddav-ns-dav)))
                     "application/xml; charset=utf-8"
                     '(("Depth" . "0")))))
        (unwind-protect
            (let* ((status (ecard-carddav--get-http-status buffer))
                   (xml (when (and status (= status 207))
                          (ecard-carddav--parse-xml-response buffer))))
              (when xml
                (let ((principal (ecard-carddav--extract-principal-url
                                  xml resolved-url)))
                  (oset server principal-url principal))))
          (kill-buffer buffer))))
    server))

(defun ecard-carddav--extract-principal-url (xml base-url)
  "Extract principal URL from PROPFIND response XML.
BASE-URL is used to resolve relative URLs.
Returns absolute URL string."
  (let ((hrefs (ecard-carddav--dom-by-tag-qname xml 'current-user-principal
                                                ecard-carddav-ns-dav)))
    (when hrefs
      (let ((href-node (ecard-carddav--dom-by-tag-qname (car hrefs) 'href
                                                        ecard-carddav-ns-dav)))
        (when href-node
          (let ((href (dom-text (car href-node))))
            ;; HREF should already be absolute or server-relative
            (if (string-prefix-p "http" href)
                href
              ;; Build full URL from base
              (let ((parsed-base (url-generic-parse-url base-url)))
                (format "%s://%s%s"
                        (url-type parsed-base)
                        (url-host parsed-base)
                        href)))))))))

(defun ecard-carddav-discover-addressbook-home (server)
  "Discover addressbook-home-set URL for SERVER.
Requires principal-url to be set.
Updates SERVER object with addressbook-home-url.
Returns SERVER."
  (unless (oref server principal-url)
    (ecard-carddav-discover-principal server))
  (let* ((principal-url (oref server principal-url))
         (auth (ecard-carddav--get-auth server)))
    (unless principal-url
      (signal 'ecard-carddav-error '("Principal URL not set after discovery")))
    (let ((buffer (ecard-carddav--request-with-retry
                   "PROPFIND" principal-url auth
                   (ecard-carddav--propfind-body
                    `(("addressbook-home-set" . ,ecard-carddav-ns-carddav)))
                   "application/xml; charset=utf-8"
                   '(("Depth" . "0")))))
      (unwind-protect
          (let* ((status (ecard-carddav--get-http-status buffer))
                 (xml (when (and status (= status 207))
                        (ecard-carddav--parse-xml-response buffer))))
            (when xml
              (let ((home-url (ecard-carddav--extract-addressbook-home-url xml principal-url)))
                (oset server addressbook-home-url home-url))))
        (kill-buffer buffer)))
    server))

(defun ecard-carddav--extract-addressbook-home-url (xml base-url)
  "Extract addressbook-home-set URL from PROPFIND response XML.
BASE-URL is used to resolve relative URLs.
Returns absolute URL string."
  (let ((home-sets (ecard-carddav--dom-by-tag-qname xml 'addressbook-home-set
                                                    ecard-carddav-ns-carddav)))
    (when home-sets
      (let ((href-node (ecard-carddav--dom-by-tag-qname (car home-sets) 'href
                                                        ecard-carddav-ns-dav)))
        (when href-node
          (let ((href (dom-text (car href-node))))
            ;; HREF should already be absolute or server-relative
            (if (string-prefix-p "http" href)
                href
              ;; Build full URL from base
              (let ((parsed-base (url-generic-parse-url base-url)))
                (format "%s://%s%s"
                        (url-type parsed-base)
                        (url-host parsed-base)
                        href)))))))))

(defun ecard-carddav-discover-addressbooks (server)
  "Discover all addressbook collections for SERVER.
Requires addressbook-home-url to be set.
Updates SERVER object with list of addressbook objects.
Returns list of `ecard-carddav-addressbook' objects."
  (unless (oref server addressbook-home-url)
    (ecard-carddav-discover-addressbook-home server))
  (let* ((home-url (oref server addressbook-home-url))
         (auth (ecard-carddav--get-auth server)))
    (unless home-url
      (signal 'ecard-carddav-error '("Addressbook home URL not set after discovery")))
    (let ((buffer (ecard-carddav--request-with-retry
                   "PROPFIND" home-url auth
                   (ecard-carddav--propfind-body
                    `(("resourcetype" . ,ecard-carddav-ns-dav)
                      ("displayname" . ,ecard-carddav-ns-dav)
                      ("addressbook-description" . ,ecard-carddav-ns-carddav)
                      ("getctag" . ,ecard-carddav-ns-cs)
                      ("sync-token" . ,ecard-carddav-ns-dav)))
                   "application/xml; charset=utf-8"
                   '(("Depth" . "1")))))
      (unwind-protect
          (let* ((status (ecard-carddav--get-http-status buffer))
                 (xml (when (and status (= status 207))
                        (ecard-carddav--parse-xml-response buffer)))
                 (addressbooks (when xml
                                 (ecard-carddav--parse-addressbooks xml server home-url))))
            (oset server addressbooks addressbooks)
            addressbooks)
        (kill-buffer buffer)))))

(defun ecard-carddav--parse-addressbooks (xml server base-url)
  "Parse addressbook collections from PROPFIND response XML.
SERVER is the parent server object.
BASE-URL is used to resolve relative URLs.
Returns list of `ecard-carddav-addressbook' objects."
  (let ((responses (ecard-carddav--dom-by-tag-qname xml 'response ecard-carddav-ns-dav))
        (addressbooks nil))
    (dolist (response responses)
      (let* ((href-node (ecard-carddav--dom-by-tag-qname response 'href ecard-carddav-ns-dav))
             (href (when href-node (dom-text (car href-node))))
             (propstat (ecard-carddav--dom-by-tag-qname response 'propstat ecard-carddav-ns-dav))
             (prop (when propstat (ecard-carddav--dom-by-tag-qname (car propstat) 'prop
                                                                   ecard-carddav-ns-dav)))
             (resourcetype (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'resourcetype
                                                                       ecard-carddav-ns-dav)))
             (is-addressbook (and resourcetype
                                  (ecard-carddav--dom-by-tag-qname (car resourcetype) 'addressbook
                                                                   ecard-carddav-ns-carddav))))
        (when (and href is-addressbook)
          (let* ((url (ecard-carddav--resolve-url href base-url))
                 (displayname-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'displayname
                                                                               ecard-carddav-ns-dav)))
                 (displayname (when displayname-node (dom-text (car displayname-node))))
                 (desc-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'addressbook-description
                                                                        ecard-carddav-ns-carddav)))
                 (description (when desc-node (dom-text (car desc-node))))
                 (ctag-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'getctag
                                                                        ecard-carddav-ns-cs)))
                 (ctag (when ctag-node (dom-text (car ctag-node))))
                 (sync-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'sync-token
                                                                        ecard-carddav-ns-dav)))
                 (sync-token (when sync-node (dom-text (car sync-node)))))
            (push (ecard-carddav-addressbook
                   :server server
                   :url url
                   :display-name displayname
                   :description description
                   :ctag ctag
                   :sync-token sync-token)
                  addressbooks)))))
    (nreverse addressbooks)))

;;; URL resolution

(defun ecard-carddav--resolve-url (href base-url)
  "Resolve HREF against BASE-URL.
Returns absolute URL string."
  (if (string-prefix-p "http" href)
      href
    (let ((parsed-base (url-generic-parse-url base-url)))
      (if (string-prefix-p "/" href)
          ;; Absolute path
          (format "%s://%s%s"
                  (url-type parsed-base)
                  (url-host parsed-base)
                  href)
        ;; Relative path
        (let ((base-path (url-filename parsed-base)))
          (format "%s://%s%s%s"
                  (url-type parsed-base)
                  (url-host parsed-base)
                  (file-name-directory base-path)
                  href))))))

;;; Resource operations

(defun ecard-carddav-list-resources (addressbook)
  "List all vCard resources in ADDRESSBOOK.
Returns list of `ecard-carddav-resource' objects with ETags but no vCard data.
Updates ADDRESSBOOK resources slot.

H-CARDDAV-17: a non-207 response (401, 403, 5xx, ...) must signal
`ecard-carddav-http-error' rather than silently returning nil.
Otherwise `ecard-carddav-sync-full' bumps `last-sync-token' /
`last-ctag' to the server values it never actually saw, and the
subsequent incremental sync thinks the addressbook is caught up."
  (let* ((server (oref addressbook server))
         (auth (ecard-carddav--get-auth server))
         (url (oref addressbook url))
         (buffer (ecard-carddav--request-with-retry
                  "PROPFIND" url auth
                  (ecard-carddav--propfind-body
                   `(("getetag" . ,ecard-carddav-ns-dav)
                     ("getcontenttype" . ,ecard-carddav-ns-dav)))
                  "application/xml; charset=utf-8"
                  '(("Depth" . "1")))))
    (unwind-protect
        (let ((status (ecard-carddav--get-http-status buffer)))
          (cond
           ((null status)
            (signal 'ecard-carddav-http-error
                    (list "PROPFIND list-resources: malformed response (no HTTP status)" url)))
           ((/= status 207)
            (signal 'ecard-carddav-http-error
                    (list "PROPFIND list-resources failed" status url)))
           (t
            (let* ((xml (ecard-carddav--parse-xml-response buffer))
                   (resources (when xml
                                (ecard-carddav--parse-resources xml addressbook url))))
              (oset addressbook resources resources)
              resources))))
      (kill-buffer buffer))))

(defun ecard-carddav--parse-resources (xml addressbook base-url)
  "Parse vCard resources from PROPFIND response XML.
ADDRESSBOOK is the parent addressbook object.
BASE-URL is used to resolve relative URLs.
Returns list of `ecard-carddav-resource' objects."
  (let ((responses (ecard-carddav--dom-by-tag-qname xml 'response ecard-carddav-ns-dav))
        (addressbook-url (oref addressbook url))
        (resources nil))
    (dolist (response responses)
      (let* ((href-node (ecard-carddav--dom-by-tag-qname response 'href ecard-carddav-ns-dav))
             (href (when href-node (dom-text (car href-node))))
             (propstat (ecard-carddav--dom-by-tag-qname response 'propstat ecard-carddav-ns-dav))
             (prop (when propstat (ecard-carddav--dom-by-tag-qname (car propstat) 'prop
                                                                   ecard-carddav-ns-dav)))
             (content-type-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'getcontenttype
                                                                            ecard-carddav-ns-dav)))
             (content-type (when content-type-node (dom-text (car content-type-node)))))
        ;; Only include vCard resources, not the addressbook collection itself
        ;; Content-type check is optional since some servers don't return it
        (when (and href
                   (or (null content-type)  ; No content-type returned
                       (string-match-p "text/vcard" content-type)))  ; Or it's a vcard
          (let* ((url (ecard-carddav--resolve-url href base-url))
                 ;; Skip if this is the addressbook collection itself
                 (is-collection (string= url addressbook-url)))
            (unless is-collection
              (let* ((etag-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'getetag
                                                                            ecard-carddav-ns-dav)))
                     (etag-raw (when etag-node (dom-text (car etag-node))))
                     (etag (ecard-carddav--normalize-etag etag-raw))
                     (path (url-filename (url-generic-parse-url url))))
                (push (ecard-carddav-resource
                       :addressbook addressbook
                       :url url
                       :path path
                       :etag etag)
                      resources)))))))
    (nreverse resources)))

(defun ecard-carddav-get-resource (addressbook path-or-url)
  "Get vCard resource at PATH-OR-URL from ADDRESSBOOK.
PATH-OR-URL can be a full URL or a path relative to addressbook.
Returns `ecard-carddav-resource' object with vCard data populated.
Signals error if resource not found."
  (let* ((server (oref addressbook server))
         (auth (ecard-carddav--get-auth server))
         (url (if (string-prefix-p "http" path-or-url)
                  path-or-url
                (ecard-carddav--resolve-url path-or-url (oref addressbook url))))
         (buffer (ecard-carddav--request-with-retry "GET" url auth)))
    (unwind-protect
        (let ((status (ecard-carddav--get-http-status buffer)))
          (cond
           ((= status 200)
            (let ((etag (ecard-carddav--get-http-header buffer "ETag"))
                  (ecard-data (with-current-buffer buffer
                                (goto-char (point-min))
                                (when (re-search-forward "\r?\n\r?\n" nil t)
                                  (decode-coding-string
                                   (buffer-substring (point) (point-max))
                                   'utf-8)))))
              (setq etag (ecard-carddav--normalize-etag etag))
              (let ((ecard-obj (ecard-compat-parse ecard-data))
                    (le (if (and ecard-data (string-match-p "\r\n" ecard-data))
                            'crlf 'lf)))
                (ecard-carddav-resource
                 :addressbook addressbook
                 :url url
                 :path (url-filename (url-generic-parse-url url))
                 :etag etag
                 :ecard ecard-obj
                 :ecard-data ecard-data
                 :line-endings le))))
           ((= status 404)
            (signal 'ecard-carddav-not-found-error
                    (list "Resource not found" url)))
           (t
            (signal 'ecard-carddav-http-error
                    (list "Failed to get resource" status url)))))
      (kill-buffer buffer))))

(defun ecard-carddav-put-ecard (addressbook path-or-url ecard-obj
                                            &optional etag line-endings)
  "Create or update vCard resource at PATH-OR-URL in ADDRESSBOOK.
VCARD-OBJ is the ecard object to store.

ETAG controls concurrency semantics, per RFC 6352 §6.3.2:
  non-nil -> update only if server ETag matches (`If-Match: <etag>')
  nil     -> create only if resource does not yet exist (`If-None-Match: *')
Both forms cause the server to return 412 Precondition Failed instead of
silently overwriting; that condition is reported as `ecard-carddav-conflict-error'.

LINE-ENDINGS controls the line ending style of the uploaded data:
  `crlf' - use CRLF (RFC 6350 standard, the default)
  `lf'   - convert to LF (for servers that store LF on disk)
  nil    - same as `crlf'

Returns updated `ecard-carddav-resource' object.

The vCard version used for serialization is determined by:
1. Addressbook's :version slot (if set)
2. Otherwise, server's :version slot (defaults to \"4.0\")

Set server or addressbook :version to \"3.0\" for compatibility with
servers that only support vCard 3.0 (e.g., Radicale)."
  (let* ((server (oref addressbook server))
         (version (or (oref addressbook version)
                      (oref server version)
                      "4.0")))
    (ecard-carddav-put-data
     addressbook path-or-url
     (if (string= version "3.0")
         (ecard-compat-serialize ecard-obj)
       (ecard-serialize ecard-obj))
     version etag line-endings ecard-obj)))

(defun ecard-carddav-put-data (addressbook path-or-url serialized version
                                           &optional etag line-endings
                                           ecard-obj)
  "Store vCard text SERIALIZED at PATH-OR-URL in ADDRESSBOOK.
VERSION is the vCard version of SERIALIZED, \"3.0\" or \"4.0\".
ETAG and LINE-ENDINGS are as for `ecard-carddav-put-ecard', which
see.  ECARD-OBJ is the ecard object that SERIALIZED stands for; it
becomes the `ecard' of the resource that is returned.

Use this to send a card whose text must reach the server as it is,
such as one that holds lines the serializers would not reproduce."
  (let* ((server (oref addressbook server))
         (auth (ecard-carddav--get-auth server))
         (url (if (string-prefix-p "http" path-or-url)
                  path-or-url
                (ecard-carddav--resolve-url path-or-url (oref addressbook url))))
         ;; H-CARDDAV-10: always normalize the serializer's output
         ;; to a canonical line-ending FIRST and then convert to the
         ;; caller's preference.  The previous implementation only
         ;; touched line endings when LINE-ENDINGS was `lf', so a
         ;; serializer that emitted bare LF (a 3.0 path on some
         ;; platforms) silently went out without CRLF normalization
         ;; even though RFC 6350 §3.2 mandates CRLF on the wire.  We
         ;; strip CR and re-add CRLF (or keep LF if explicitly
         ;; requested) so the body shape is deterministic regardless
         ;; of which serializer ran.
         (lf-text (replace-regexp-in-string "\r\n" "\n" serialized))
         (final-text (if (eq line-endings 'lf)
                         lf-text
                       (replace-regexp-in-string "\n" "\r\n" lf-text)))
         (ecard-data (encode-coding-string final-text 'utf-8))
         ;; H-CARDDAV-10: include `version=3.0' or `version=4.0' in
         ;; the Content-Type so legacy 3.0-only servers do not
         ;; reject a 4.0-flavored body and modern 4.0 servers do
         ;; not get confused by missing version metadata.  RFC 6350
         ;; §10.1 registers `version' as a media-type parameter.
         (content-type (format "text/vcard; charset=utf-8; version=%s"
                               version))
         ;; RFC 6352 §6.3.2: a create-PUT must carry If-None-Match: * so
         ;; that two clients picking the same UID-derived path cannot
         ;; silently clobber each other.  An update-PUT must carry the
         ;; last-known ETag so that a concurrent edit on the server is
         ;; detected (412) instead of overwritten.
         (headers (if etag
                      (list (cons "If-Match" (format "\"%s\"" etag)))
                    (list (cons "If-None-Match" "*"))))
         (buffer (ecard-carddav--request-with-retry
                  "PUT" url auth ecard-data content-type headers)))
    (unwind-protect
        (let ((status (ecard-carddav--get-http-status buffer)))
          (cond
           ((or (= status 201) (= status 204))
            (let ((new-etag (ecard-carddav--get-http-header buffer "ETag")))
              (when new-etag
                (setq new-etag (ecard-carddav--normalize-etag new-etag)))
              (ecard-carddav-resource
               :addressbook addressbook
               :url url
               :path (url-filename (url-generic-parse-url url))
               :etag new-etag
               :ecard ecard-obj
               :ecard-data final-text
               :line-endings (if (eq line-endings 'lf) 'lf 'crlf))))
           ((= status 412)
            (signal 'ecard-carddav-conflict-error
                    (list (if etag
                              "ETag mismatch - resource modified by another client"
                            "Resource already exists - refusing to overwrite")
                          url)))
           (t
            (signal 'ecard-carddav-http-error
                    (list "Failed to put resource" status url)))))
      (kill-buffer buffer))))

(defun ecard-carddav-delete-resource (addressbook path-or-url &optional etag)
  "Delete vCard resource at PATH-OR-URL from ADDRESSBOOK.
ETAG is optional - if provided, uses If-Match for concurrency control.
Returns t on success.
Signals conflict error if ETAG doesn't match."
  (let* ((server (oref addressbook server))
         (auth (ecard-carddav--get-auth server))
         (url (if (string-prefix-p "http" path-or-url)
                  path-or-url
                (ecard-carddav--resolve-url path-or-url (oref addressbook url))))
         (headers (when etag
                    (list (cons "If-Match" (format "\"%s\"" etag)))))
         (buffer (ecard-carddav--request-with-retry "DELETE" url auth nil nil headers)))
    (unwind-protect
        (let ((status (ecard-carddav--get-http-status buffer)))
          (cond
           ((or (= status 204) (= status 200))
            t)
           ((= status 404)
            (signal 'ecard-carddav-not-found-error
                    (list "Resource not found" url)))
           ((= status 412)
            (signal 'ecard-carddav-conflict-error
                    (list "ETag mismatch - resource modified" url)))
           (t
            (signal 'ecard-carddav-http-error
                    (list "Failed to delete resource" status url)))))
      (kill-buffer buffer))))

;;;###autoload
(defun ecard-carddav-change-uid (addressbook old-path-or-url new-uid)
  "Change the UID of a vCard resource from OLD-PATH-OR-URL to NEW-UID.
ADDRESSBOOK is the addressbook object containing the resource.
OLD-PATH-OR-URL is the current path or URL of the resource.
NEW-UID is the new UID value to assign.

This operation:
1. Fetches the current vCard from the server
2. Modifies its UID to NEW-UID
3. Deletes the old vCard resource
4. Creates a new vCard resource with the new UID

Returns the new `ecard-carddav-resource' object with updated UID.

Note: This is effectively a delete + create operation. The new resource
path will be derived from the NEW-UID (typically NEWUID.vcf).

Signals error if:
- The old resource is not found
- The new UID already exists
- Network or permission errors occur

Example:
  (ecard-carddav-change-uid addressbook
                            \"/contacts/old.vcf\"
                            \"urn:uuid:new-uuid-here\")"
  (interactive
   (let* ((addressbook (if (and (boundp 'ecard-display--addressbook)
                                ecard-display--addressbook)
                           ecard-display--addressbook
                         (error "No addressbook context available")))
          (old-path (read-string "Old resource path or URL: "))
          (new-uid (read-string "New UID: ")))
     (list addressbook old-path new-uid)))

  ;; Step 1: Fetch the current resource
  (message "Fetching current vCard...")
  (let* ((resource (ecard-carddav-get-resource addressbook old-path-or-url))
         (ecard-obj (oref resource ecard))
         (old-etag (oref resource etag))
         (old-url (oref resource url)))

    ;; Step 2: Modify the UID
    (message "Modifying UID to %s..." new-uid)
    (ecard-set-property ecard-obj 'uid new-uid)

    ;; Step 3: Generate new path based on new UID
    ;; Use a sanitized version of the UID for the filename
    (let* ((sanitized-uid (replace-regexp-in-string "[^a-zA-Z0-9-]" "-" new-uid))
           (new-path (concat sanitized-uid ".vcf"))
           (new-resource nil))

      ;; Step 4: Create the new vCard (this will fail if UID already exists)
      (message "Creating new vCard at %s..." new-path)
      (condition-case err
          (setq new-resource (ecard-carddav-put-ecard addressbook new-path ecard-obj))
        (error
         (message "Failed to create new vCard: %s" (error-message-string err))
         (signal (car err) (cdr err))))

      ;; Step 5: Delete the old vCard (only if creation succeeded)
      (message "Deleting old vCard at %s..." old-path-or-url)
      (condition-case err
          (ecard-carddav-delete-resource addressbook old-url old-etag)
        (error
         ;; If deletion fails, try to clean up the new resource
         (message "Warning: Failed to delete old vCard: %s" (error-message-string err))
         (message "Attempting to delete newly created vCard to rollback...")
         (ignore-errors
           (ecard-carddav-delete-resource addressbook (oref new-resource url)))
         (signal (car err) (cdr err))))

      (message "UID changed successfully from %s to %s"
               (or (ecard-get-property-value ecard-obj 'uid) "unknown")
               new-uid)
      new-resource)))

;;; addressbook-multiget REPORT

(defun ecard-carddav-multiget-resources (addressbook resource-paths)
  "Fetch multiple vCard resources in a single request using addressbook-multiget.
ADDRESSBOOK is the addressbook object.
RESOURCE-PATHS is a list of resource paths to fetch.
Returns list of `ecard-carddav-resource' objects with ecard data populated.

This uses the CardDAV addressbook-multiget REPORT (RFC 6352) to batch-fetch
multiple vCards in a single HTTP request, which is much more efficient than
individual GET requests."
  (when (null resource-paths)
    (signal 'ecard-carddav-error '("No resource paths provided")))

  (let* ((server (oref addressbook server))
         (auth (ecard-carddav--get-auth server))
         (url (oref addressbook url))
         (body (ecard-carddav--multiget-body resource-paths))
         ;; RFC 6352 §8.7: addressbook-multiget REPORT MUST be sent with
         ;; Depth: 0.  Strict servers (Apple, SabreDAV) reject Depth: 1
         ;; with 400 Bad Request.  Resource enumeration is via the <href>
         ;; elements in the body, not collection traversal.
         (buffer (ecard-carddav--request-with-retry
                  "REPORT" url auth body
                  "application/xml; charset=utf-8"
                  '(("Depth" . "0")))))
    (unwind-protect
        (let* ((status (ecard-carddav--get-http-status buffer))
               ;; Detect line endings from raw buffer before XML parsing
               ;; normalizes \r\n to \n in text nodes.
               (server-le (with-current-buffer buffer
                            (save-excursion
                              (goto-char (point-min))
                              (if (re-search-forward "\r\n" nil t) 'crlf 'lf))))
               (xml (when (and status (= status 207))
                      (ecard-carddav--parse-xml-response buffer))))
          (when xml
            (ecard-carddav--parse-multiget-response xml addressbook server-le)))
      (kill-buffer buffer))))

(defun ecard-carddav--multiget-body (resource-paths)
  "Create addressbook-multiget REPORT request body for RESOURCE-PATHS."
  (with-temp-buffer
    (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
    (insert (format "<C:addressbook-multiget xmlns=\"%s\" xmlns:C=\"%s\">\n"
                    ecard-carddav-ns-dav
                    ecard-carddav-ns-carddav))
    (insert "  <prop>\n")
    (insert "    <getetag/>\n")
    (insert "    <C:address-data/>\n")
    (insert "  </prop>\n")
    (dolist (path resource-paths)
      (insert (format "  <href>%s</href>\n" (ecard-carddav--xml-escape-string path))))
    (insert "</C:addressbook-multiget>\n")
    (buffer-string)))

(defun ecard-carddav--xml-escape-string (str)
  "Escape STR for use in XML content."
  (replace-regexp-in-string
   "[<>&\"]"
   (lambda (match)
     (pcase match
       ("<" "&lt;")
       (">" "&gt;")
       ("&" "&amp;")
       ("\"" "&quot;")))
   str))

(defun ecard-carddav--parse-multiget-response (xml addressbook &optional line-endings)
  "Parse addressbook-multiget REPORT response XML.
ADDRESSBOOK is the parent addressbook object.
LINE-ENDINGS is the detected line ending style (`crlf' or `lf')
from the raw response buffer.
Returns list of `ecard-carddav-resource' objects with ecard data populated."
  (let ((responses (ecard-carddav--dom-by-tag-qname xml 'response ecard-carddav-ns-dav))
        (resources nil))
    (dolist (response responses)
      (let* ((href-node (ecard-carddav--dom-by-tag-qname response 'href ecard-carddav-ns-dav))
             (href (when href-node (dom-text (car href-node))))
             (propstat (ecard-carddav--dom-by-tag-qname response 'propstat ecard-carddav-ns-dav))
             (status-node (when propstat
                            (ecard-carddav--dom-by-tag-qname (car propstat) 'status
                                                             ecard-carddav-ns-dav)))
             (status-text (when status-node (dom-text (car status-node))))
             (is-success (and status-text (string-match-p "200" status-text))))

        (when (and href is-success)
          (let* ((prop (when propstat
                         (ecard-carddav--dom-by-tag-qname (car propstat) 'prop
                                                          ecard-carddav-ns-dav)))
                 (etag-node (when prop
                              (ecard-carddav--dom-by-tag-qname (car prop) 'getetag
                                                               ecard-carddav-ns-dav)))
                 (etag (when etag-node (dom-text (car etag-node))))
                 (address-data-node (when prop
                                      (ecard-carddav--dom-by-tag-qname (car prop) 'address-data
                                                                       ecard-carddav-ns-carddav)))
                 (ecard-data (when address-data-node (dom-text (car address-data-node)))))

            (when ecard-data
              (setq etag (ecard-carddav--normalize-etag etag))

              ;; Parse vCard data
              (condition-case err
                  (let* ((ecard-obj (ecard-compat-parse ecard-data))
                         (path (if (string-prefix-p "http" href)
                                   (url-filename (url-generic-parse-url href))
                                 href))
                         (url (if (string-prefix-p "http" href)
                                  href
                                (ecard-carddav--resolve-url href (oref addressbook url)))))
                    (push (ecard-carddav-resource
                           :addressbook addressbook
                           :url url
                           :path path
                           :etag etag
                           :ecard ecard-obj
                           :ecard-data ecard-data
                           :line-endings (or line-endings 'crlf))
                          resources))
                (error
                 (message "Failed to parse vCard at %s: %s" href (error-message-string err)))))))))
    (nreverse resources)))

(provide 'ecard-carddav)
;;; ecard-carddav.el ends here
