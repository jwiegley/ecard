;;; ecard.el --- Complete vCard 4.0 (RFC 6350) parser and serializer -*- lexical-binding: t; -*-

;; Copyright (C) 2025 John Wiegley

;; Author: John Wiegley <johnw@gnu.org>
;; Version: 1.0.0
;; Package-Requires: ((emacs "25.1"))
;; Keywords: comm, data, ecard
;; URL: https://github.com/jwiegley/dot-emacs

;;; Commentary:

;; This package provides complete vCard 4.0 (RFC 6350) support for Emacs
;; using EIEIO object-oriented programming.
;;
;; Features:
;; - Full RFC 6350 section 6 property support
;; - EIEIO-based object model
;; - Robust parsing with line unfolding and value unescaping
;; - Proper serialization with line folding and value escaping
;; - UTF-8 support
;; - Validation of required properties
;;
;; Example usage:
;;
;;   ;; Parse from string
;;   (setq card (ecard-parse "BEGIN:VCARD\nVERSION:4.0\nFN:John Doe\nEND:VCARD"))
;;
;;   ;; Parse from file
;;   (setq card (ecard-parse-file "~/contact.vcf"))
;;
;;   ;; Create programmatically
;;   (setq card (ecard-create :fn "John Doe"
;;                            :email "john@example.com"
;;                            :tel "+1-555-1234"))
;;
;;   ;; Serialize to string
;;   (ecard-serialize card)
;;
;;   ;; Write to file
;;   (ecard-write-file card "~/output.vcf")

;;; Code:

(require 'cl-lib)

;;; Custom group

(defgroup ecard nil
  "Library for vCard 4.0 (RFC 6350) support."
  :group 'comm
  :prefix "ecard-")

;;; Error conditions

(define-error 'ecard-parse-error "vCard parse error")
(define-error 'ecard-validation-error "vCard validation error")

;;; EIEIO Classes

;; MIGRATION NOTE: Converted from EIEIO defclass to cl-defstruct for performance
;; Expected improvements: 2-3x faster instantiation, 2-5x faster slot access
(cl-defstruct (ecard-property
               (:constructor ecard-property-create
                             (&key (group nil) (name "") (parameters nil) (value "")))
               (:copier nil)
               (:predicate ecard-property-p))
  "Represents a single vCard property with optional group, parameters, and value."
  (group nil :type (or null string)
         :documentation "Property group prefix (e.g., \"item1\" in \"item1.TEL\").")
  (name "" :type string
        :documentation "Property name in uppercase (e.g., \"TEL\", \"EMAIL\").")
  (parameters nil :type list
              :documentation "Property parameters as alist ((PARAM-NAME . param-value) ...).")
  (value "" :type (or string list)
         :documentation "Property value; list for structured properties (N, ADR)."))

;; Backward compatibility wrapper for old EIEIO-style constructor
(defun ecard-property (&rest args)
  "Create ecard-property struct.
Accepts keyword arguments :group, :name, :parameters, :value for compatibility."
  (apply #'ecard-property-create args))

;; MIGRATION NOTE: Converted from EIEIO defclass to cl-defstruct for performance
;; Expected improvements: 2-3x faster instantiation, 2-5x faster slot access, 20-40% memory reduction
;; All 36 vCard 4.0 properties stored as lists of ecard-property structs
(cl-defstruct (ecard
               ;; Keyword constructor: callers pass slot keywords (`:fn',
               ;; `:email', ...) and the constructor wires them into the
               ;; right slots.  The previous default positional constructor
               ;; meant `(apply #'ecard--create-internal '(:fn ... :email ...))'
               ;; assigned `:fn' to slot `version', `(...)' to `source',
               ;; `:email' to `kind', and so on -- a silent corruption
               ;; (H-CORE-8 in REVIEW-FINDINGS.md).
               (:constructor ecard--create-internal
                             (&key version source kind xml fn n nickname
                                   photo bday anniversary gender adr tel
                                   email impp lang geo tz title role logo
                                   org member related categories note
                                   prodid rev sound uid clientpidmap url
                                   key fburl caladruri caluri extended))
               (:copier nil)
               (:predicate ecard-p))
  "Represents a complete vCard 4.0 object with all RFC 6350 section 6 properties.
Each slot stores a list of ecard-property structs for that property type.
The :extended slot uses an alist structure: ((x-name . (list of ecard-property)) ...)."
  (version nil :type list
           :documentation "VERSION property (always \"4.0\").")
  (source nil :type list
          :documentation "SOURCE property.")
  (kind nil :type list
        :documentation "KIND property (individual, group, org, location).")
  (xml nil :type list
       :documentation "XML property.")
  (fn nil :type list
      :documentation "FN (formatted name) property - REQUIRED, can be multiple.")
  (n nil :type list
     :documentation "N (structured name) property.")
  (nickname nil :type list
            :documentation "NICKNAME property.")
  (photo nil :type list
         :documentation "PHOTO property.")
  (bday nil :type list
        :documentation "BDAY (birthday) property.")
  (anniversary nil :type list
               :documentation "ANNIVERSARY property.")
  (gender nil :type list
          :documentation "GENDER property.")
  (adr nil :type list
       :documentation "ADR (structured address) property.")
  (tel nil :type list
       :documentation "TEL (telephone) property.")
  (email nil :type list
         :documentation "EMAIL property.")
  (impp nil :type list
        :documentation "IMPP (instant messaging and presence protocol) property.")
  (lang nil :type list
        :documentation "LANG (language) property.")
  (geo nil :type list
       :documentation "GEO (geographical position) property.")
  (tz nil :type list
      :documentation "TZ (time zone) property.")
  (title nil :type list
         :documentation "TITLE property.")
  (role nil :type list
        :documentation "ROLE property.")
  (logo nil :type list
        :documentation "LOGO property.")
  (org nil :type list
       :documentation "ORG (organization) property.")
  (member nil :type list
          :documentation "MEMBER property.")
  (related nil :type list
           :documentation "RELATED property.")
  (categories nil :type list
              :documentation "CATEGORIES property.")
  (note nil :type list
        :documentation "NOTE property.")
  (prodid nil :type list
          :documentation "PRODID (product identifier) property.")
  (rev nil :type list
       :documentation "REV (revision) property.")
  (sound nil :type list
         :documentation "SOUND property.")
  (uid nil :type list
       :documentation "UID (unique identifier) property.")
  (clientpidmap nil :type list
                :documentation "CLIENTPIDMAP property.")
  (url nil :type list
       :documentation "URL property.")
  (key nil :type list
       :documentation "KEY (public key) property.")
  (fburl nil :type list
         :documentation "FBURL (free/busy URL) property.")
  (caladruri nil :type list
             :documentation "CALADRURI (calendar address URI) property.")
  (caluri nil :type list
          :documentation "CALURI (calendar URI) property.")
  (extended nil :type list
            :documentation "Alist for X-* properties: ((x-name . (list of ecard-property)) ...)."))

;; Smart constructor for ecard struct
(defun ecard-create-struct (&rest args)
  "Create ecard struct with keyword arguments.
ARGS is a plist of slot names and values.
Handles list initialization for multi-value properties.
All slots default to nil if not provided.

Example:
  (ecard-create-struct :fn (list prop1) :email (list prop2 prop3))"
  (apply #'ecard--create-internal args))

;; Backward compatibility wrapper for old EIEIO-style constructor
(defun ecard (&rest args)
  "Create ecard struct.
Accepts keyword arguments for all slots for backward compatibility.
If called with no args, creates empty ecard with all slots nil."
  (if args
      (apply #'ecard-create-struct args)
    (ecard--create-internal)))

;; Dynamic slot access helpers for migration from EIEIO
;; These replace slot-value and slot-exists-p for dynamic slot names
(defun ecard--slot-value (vc slot-name)
  "Get value of SLOT-NAME from ecard struct VC.
SLOT-NAME can be a symbol like \\='fn or \\='email, or a keyword like \\=:fn.
Returns nil if slot doesn't exist."
  ;; Normalize keyword to symbol (e.g., :note -> note)
  (when (keywordp slot-name)
    (setq slot-name (intern (substring (symbol-name slot-name) 1))))
  (pcase slot-name
    ('version (ecard-version vc))
    ('source (ecard-source vc))
    ('kind (ecard-kind vc))
    ('xml (ecard-xml vc))
    ('fn (ecard-fn vc))
    ('n (ecard-n vc))
    ('nickname (ecard-nickname vc))
    ('photo (ecard-photo vc))
    ('bday (ecard-bday vc))
    ('anniversary (ecard-anniversary vc))
    ('gender (ecard-gender vc))
    ('adr (ecard-adr vc))
    ('tel (ecard-tel vc))
    ('email (ecard-email vc))
    ('impp (ecard-impp vc))
    ('lang (ecard-lang vc))
    ('geo (ecard-geo vc))
    ('tz (ecard-tz vc))
    ('title (ecard-title vc))
    ('role (ecard-role vc))
    ('logo (ecard-logo vc))
    ('org (ecard-org vc))
    ('member (ecard-member vc))
    ('related (ecard-related vc))
    ('categories (ecard-categories vc))
    ('note (ecard-note vc))
    ('prodid (ecard-prodid vc))
    ('rev (ecard-rev vc))
    ('sound (ecard-sound vc))
    ('uid (ecard-uid vc))
    ('clientpidmap (ecard-clientpidmap vc))
    ('url (ecard-url vc))
    ('key (ecard-key vc))
    ('fburl (ecard-fburl vc))
    ('caladruri (ecard-caladruri vc))
    ('caluri (ecard-caluri vc))
    ('extended (ecard-extended vc))
    (_ nil)))

(defun ecard--set-slot-value (vc slot-name value)
  "Set SLOT-NAME in ecard struct VC to VALUE.
SLOT-NAME can be a symbol like \\='fn or \\='email, or a keyword like \\=:fn.
Signals \\='invalid-slot-name error if SLOT-NAME is not a valid ecard slot."
  ;; Normalize keyword to symbol (e.g., :note -> note)
  (when (keywordp slot-name)
    (setq slot-name (intern (substring (symbol-name slot-name) 1))))
  (pcase slot-name
    ('version (setf (ecard-version vc) value))
    ('source (setf (ecard-source vc) value))
    ('kind (setf (ecard-kind vc) value))
    ('xml (setf (ecard-xml vc) value))
    ('fn (setf (ecard-fn vc) value))
    ('n (setf (ecard-n vc) value))
    ('nickname (setf (ecard-nickname vc) value))
    ('photo (setf (ecard-photo vc) value))
    ('bday (setf (ecard-bday vc) value))
    ('anniversary (setf (ecard-anniversary vc) value))
    ('gender (setf (ecard-gender vc) value))
    ('adr (setf (ecard-adr vc) value))
    ('tel (setf (ecard-tel vc) value))
    ('email (setf (ecard-email vc) value))
    ('impp (setf (ecard-impp vc) value))
    ('lang (setf (ecard-lang vc) value))
    ('geo (setf (ecard-geo vc) value))
    ('tz (setf (ecard-tz vc) value))
    ('title (setf (ecard-title vc) value))
    ('role (setf (ecard-role vc) value))
    ('logo (setf (ecard-logo vc) value))
    ('org (setf (ecard-org vc) value))
    ('member (setf (ecard-member vc) value))
    ('related (setf (ecard-related vc) value))
    ('categories (setf (ecard-categories vc) value))
    ('note (setf (ecard-note vc) value))
    ('prodid (setf (ecard-prodid vc) value))
    ('rev (setf (ecard-rev vc) value))
    ('sound (setf (ecard-sound vc) value))
    ('uid (setf (ecard-uid vc) value))
    ('clientpidmap (setf (ecard-clientpidmap vc) value))
    ('url (setf (ecard-url vc) value))
    ('key (setf (ecard-key vc) value))
    ('fburl (setf (ecard-fburl vc) value))
    ('caladruri (setf (ecard-caladruri vc) value))
    ('caluri (setf (ecard-caluri vc) value))
    ('extended (setf (ecard-extended vc) value))
    (_ (signal 'invalid-slot-name (list slot-name 'ecard)))))

(defun ecard--slot-exists-p (_vc slot-name)
  "Check if SLOT-NAME exists in ecard struct _VC.
SLOT-NAME can be a symbol like \\='fn or \\='email, or a keyword like \\=:fn.
Always returns t for valid slot names, nil otherwise."
  ;; Normalize keyword to symbol (e.g., :note -> note)
  (when (keywordp slot-name)
    (setq slot-name (intern (substring (symbol-name slot-name) 1))))
  (memq slot-name '(version source kind xml fn n nickname photo bday anniversary
                            gender adr tel email impp lang geo tz title role logo org
                            member related categories note prodid rev sound uid
                            clientpidmap url key fburl caladruri caluri extended)))

;;; Internal utility functions

(defun ecard--unfold-lines (text)
  "Unfold vCard TEXT per RFC 6350 §3.2 and split into physical lines.

§3.2 specifies that *only* a line break (CRLF) immediately followed by
a single white-space character (SPACE or HTAB) is a fold point: the
CRLF and the WSP are both removed and the lines are concatenated.

Per RFC, this means the unfolder must:

* recognize precisely CRLF+WSP, LF+WSP, or CR+WSP as a single fold
  marker (and consume the WSP, not just the line break);
* leave a CRLF that is *followed by a non-WSP character* alone --
  that's a regular line boundary;
* not collapse runs of CRLF (`\\r\\n\\r\\n[ \\t]' is a blank line then
  a leading-WSP line, not a single fold);
* tolerate bare LF/CR as line separators on input from broken
  serializers, while still preserving the physical-line structure
  between them so that `[ \\t]\\r\\n' on a line by itself is not a
  fold point.

This is implemented as a single regex pass over the raw text followed
by a final split, rather than the previous approach of pre-splitting
on any run of CR/LF (which lost the original boundary information and
fired the unfolder across blank lines)."
  (let* ((unfolded (replace-regexp-in-string
                    "\r\n[ \t]\\|\n[ \t]\\|\r[ \t]" "" text)))
    (split-string unfolded "\r\n\\|\n\\|\r" t)))

(defun ecard--unescape-value (value)
  "Unescape vCard VALUE per RFC 6350 §3.4.

Recognized escapes are `\\\\', `\\,', `\\;', `\\n', and `\\N' (the
RFC accepts upper- or lower-case N for the newline production).  An
unrecognized escape `\\X' is preserved *as-is* with the backslash
intact: dropping the backslash silently turned `C:\\Users\\foo' into
`C:Usersfoo' on round-trip.

Walks VALUE once and accumulates characters into a list, joining at
the end; the previous implementation used `concat'-in-loop, which is
O(n^2) and pathologically slow on large NOTE / PHOTO data URIs."
  (let ((parts nil)
        (i 0)
        (len (length value)))
    (while (< i len)
      (let ((char (aref value i)))
        (cond
         ((and (= char ?\\) (< (1+ i) len))
          (let ((next (aref value (1+ i))))
            (push (pcase next
                    (?n "\n")
                    (?N "\n")
                    (?\\ "\\")
                    (?, ",")
                    (?\; ";")
                    (_ (concat "\\" (string next))))
                  parts))
          (setq i (+ i 2)))
         (t
          (push (string char) parts)
          (setq i (1+ i))))))
    (apply #'concat (nreverse parts))))

(defun ecard--split-text-list (value-string)
  "Split a text-list VALUE-STRING on unescaped commas.
Returns the list of unescaped component values.

Per RFC 6350 §3.4 the empty string IS a valid text-list component:
`CATEGORIES:foo,' has two components (`foo' and the empty string),
and `CATEGORIES:foo,,bar' has three.  The previous implementation
guarded the trailing push with `(when (> (length current) 0) ...)',
which silently dropped these empty components and disagreed with
`ecard--split-on-unescaped-semicolon', which always pushes the
final component."
  (let ((result nil)
        (parts nil)
        (i 0)
        (len (length value-string)))
    (while (< i len)
      (let ((char (aref value-string i)))
        (cond
         ((and (= char ?\\) (< (1+ i) len))
          (push (substring value-string i (+ i 2)) parts)
          (setq i (+ i 2)))
         ((= char ?,)
          (push (ecard--unescape-value (apply #'concat (nreverse parts))) result)
          (setq parts nil)
          (setq i (1+ i)))
         (t
          (push (string char) parts)
          (setq i (1+ i))))))
    (push (ecard--unescape-value (apply #'concat (nreverse parts))) result)
    (nreverse result)))

(defun ecard--split-on-unescaped-semicolon (value-string)
  "Split VALUE-STRING on unescaped semicolons.
Returns the list of unescaped component values, with empty trailing
components preserved.  Used for structured properties (N, ADR, ORG,
GENDER, CLIENTPIDMAP).

Implementation matches `ecard--split-text-list' (one canonical
state machine) so the two splitters agree on edge cases instead of
the previous accidental divergence."
  (let ((result nil)
        (parts nil)
        (i 0)
        (len (length value-string)))
    (while (< i len)
      (let ((char (aref value-string i)))
        (cond
         ((and (= char ?\\) (< (1+ i) len))
          (push (substring value-string i (+ i 2)) parts)
          (setq i (+ i 2)))
         ((= char ?\;)
          (push (ecard--unescape-value (apply #'concat (nreverse parts))) result)
          (setq parts nil)
          (setq i (1+ i)))
         (t
          (push (string char) parts)
          (setq i (1+ i))))))
    (push (ecard--unescape-value (apply #'concat (nreverse parts))) result)
    (nreverse result)))

(defconst ecard--property-value-types
  ;; Default value type per RFC 6350 §6.  Only the types relevant to
  ;; serialization escape behavior are distinguished here:
  ;;
  ;;   text         - escape \\ , and \n; do NOT escape ; or :
  ;;   text-list    - components are text-typed, joined with `,'
  ;;   compound     - components are text-typed, joined with `;' (escape ; inside components)
  ;;   uri          - emit raw, no backslash escapes (RFC 3986 reserved chars are intact)
  ;;   date-and-or-time / timestamp - emit raw
  ;;   integer      - emit raw
  ;;   float        - emit raw (single value or `;'-joined pair, e.g. GEO components)
  ;;   utc-offset   - emit raw
  ;;   language-tag - emit raw
  ;;   boolean      - emit raw (`TRUE'/`FALSE')
  ;;
  ;; The serializer's default for any unlisted property is `text', which
  ;; matches the RFC's catch-all and preserves backwards compatibility.
  '(("SOURCE"      . uri)
    ("KIND"        . text)
    ("XML"         . text)
    ("FN"          . text)
    ("N"           . compound)
    ("NICKNAME"    . text-list)
    ("PHOTO"       . uri)
    ("BDAY"        . date-and-or-time)
    ("ANNIVERSARY" . date-and-or-time)
    ("DEATHDATE"   . date-and-or-time)
    ("GENDER"      . compound)
    ("ADR"         . compound)
    ("TEL"         . uri-or-text)        ; URI by default if scheme present
    ("EMAIL"       . text)
    ("IMPP"        . uri)
    ("LANG"        . language-tag)
    ("TZ"          . text)               ; default TEXT; URI/UTC-OFFSET via VALUE=
    ("GEO"         . uri)                ; "geo:lat,lon"
    ("TITLE"       . text)
    ("ROLE"        . text)
    ("LOGO"        . uri)
    ("ORG"         . compound)
    ("MEMBER"      . uri)
    ("RELATED"     . uri-or-text)
    ("CATEGORIES"  . text-list)
    ("NOTE"        . text)
    ("PRODID"      . text)
    ("REV"         . timestamp)
    ("SOUND"       . uri)
    ("UID"         . uri-or-text)        ; servers usually emit text/urn:uuid:
    ("CLIENTPIDMAP" . compound)
    ("URL"         . uri)
    ("VERSION"     . text)
    ("KEY"         . uri-or-text)
    ("FBURL"       . uri)
    ("CALADRURI"   . uri)
    ("CALURI"      . uri))
  "Default RFC 6350 §6 value-type for each property name.
Used by the serializer to dispatch escape rules: only `text',
`text-list', and `compound' values are subject to backslash escaping;
other types are emitted verbatim.")

(defun ecard--property-value-type (prop)
  "Return the effective value type for ecard property PROP.
Honors a `VALUE=' parameter (RFC 6350 §5.2) when present, falling back
to the default type from `ecard--property-value-types', and finally to
`text' so unknown properties round-trip safely."
  (let* ((parameters (and (ecard-property-p prop) (ecard-property-parameters prop)))
         (value-param (cdr (assoc "VALUE" parameters)))
         (name (and (ecard-property-p prop)
                    (upcase (or (ecard-property-name prop) "")))))
    (cond
     (value-param
      ;; VALUE= overrides the default.  Map RFC names to internal symbols.
      (let ((v (downcase (if (eq value-param t) "" value-param))))
        (cond
         ((or (string= v "uri") (string= v "uri-list")) 'uri)
         ((string= v "text") 'text)
         ((member v '("date" "time" "date-time" "date-and-or-time"
                      "timestamp"))
          'date-and-or-time)
         ((string= v "integer") 'integer)
         ((string= v "float") 'float)
         ((string= v "boolean") 'boolean)
         ((string= v "utc-offset") 'utc-offset)
         ((string= v "language-tag") 'language-tag)
         (t 'text))))
     (t
      (or (cdr (assoc name ecard--property-value-types))
          'text)))))

(defun ecard--escape-text (value)
  "Backslash-escape a TEXT-typed VALUE per RFC 6350 §3.4.
The TEXT ABNF (`text-char') escape set is exactly `\\\\', `\\,', and
`\\n' (line-feed).  Semicolons MUST NOT be escaped in flat TEXT values;
the previous unconditional escape produced output rejected by strict
RFC 6350 readers.  CR is also encoded as `\\n' (RFC 6350 §3.4 maps any
embedded line break to the `\\n' escape; bare CRs would otherwise
collide with line folding)."
  (when value
    (setq value (replace-regexp-in-string "\\\\" "\\\\\\\\" value))
    (setq value (replace-regexp-in-string "\n" "\\\\n" value))
    (setq value (replace-regexp-in-string "\r" "\\\\n" value))
    (setq value (replace-regexp-in-string "," "\\\\," value))
    value))

(defun ecard--escape-component (value)
  "Backslash-escape a TEXT component of a structured (compound) value.
RFC 6350 §3.4 reserves `;' as the structured-value separator; inside
each component, an embedded literal `;' must be escaped along with the
TEXT escapes."
  (when value
    (let ((escaped (ecard--escape-text value)))
      (replace-regexp-in-string ";" "\\\\;" escaped))))

(defun ecard--escape-value (value)
  "Backwards-compatible TEXT escaper.
Uses the strict RFC 6350 TEXT rules (no semicolon escaping).  Older
callers that expected the previous over-escaping behavior now produce
RFC-conformant output instead.  Use `ecard--escape-component' for
components of compound (N/ADR/ORG/GENDER) values."
  (ecard--escape-text value))

(defun ecard--format-scalar-value (prop value type)
  "Format a single scalar VALUE for property PROP according to TYPE.
TEXT-typed values get `ecard--escape-text' applied; URI/date/integer/
float/boolean/timestamp/utc-offset/language-tag values are emitted
verbatim, since RFC 6350 §3.4 forbids backslash escapes outside text
values.  TYPE may be `uri-or-text', in which case scalar handling is
treated as text (servers commonly emit `urn:uuid:' UIDs as TEXT;
URIs without backslashes round-trip identically either way)."
  (ignore prop)
  (cond
   ((null value) "")
   ((memq type '(text uri-or-text)) (ecard--escape-text value))
   (t value)))

(defun ecard--split-parameters (param-string)
  "Split PARAM-STRING on semicolons, respecting quoted values.
Returns list of parameter strings. Quoted values may contain semicolons."
  (let ((result nil)
        (current "")
        (i 0)
        (len (length param-string))
        (in-quotes nil))
    (while (< i len)
      (let ((char (aref param-string i)))
        (cond
         ;; Toggle quote state
         ((eq char ?\")
          (setq current (concat current "\""))
          (setq in-quotes (not in-quotes))
          (setq i (1+ i)))
         ;; Semicolon outside quotes - split here
         ((and (eq char ?\;) (not in-quotes))
          (when (> (length (string-trim current)) 0)
            (push (string-trim current) result))
          (setq current "")
          (setq i (1+ i)))
         ;; Any other character - add to current
         (t
          (setq current (concat current (char-to-string char)))
          (setq i (1+ i))))))
    ;; Add final parameter
    (when (> (length (string-trim current)) 0)
      (push (string-trim current) result))
    (nreverse result)))

(defun ecard--parse-parameters (param-string)
  "Parse vCard parameter string PARAM-STRING into alist.
Returns ((PARAM-NAME . param-value) ...).
Properly handles quoted parameter values that may contain semicolons."
  (when (and param-string (not (string-empty-p param-string)))
    (let ((params (ecard--split-parameters param-string))
          (result nil))
      (dolist (param params)
        (if (string-match "^\\([^=]+\\)=\\(.+\\)$" param)
            (let ((key (upcase (match-string 1 param)))
                  (val (match-string 2 param)))
              ;; Remove quotes if present
              (when (and (>= (length val) 2)
                         (= (aref val 0) ?\")
                         (= (aref val (1- (length val))) ?\"))
                (setq val (substring val 1 -1)))
              (push (cons key val) result))
          ;; Parameter without value
          (push (cons (upcase param) t) result)))
      (nreverse result))))

(defun ecard--format-parameters (parameters)
  "Format PARAMETERS alist into vCard parameter string.
Returns string like \"PARAM1=val1;PARAM2=val2\" or empty string."
  (if (null parameters)
      ""
    (mapconcat (lambda (param)
                 (let ((key (car param))
                       (val (cdr param)))
                   (if (eq val t)
                       key
                     (format "%s=%s" key
                             (if (string-match-p "[;:,]" val)
                                 (format "\"%s\"" val)
                               val)))))
               parameters
               ";")))

(defun ecard--find-value-separator (str)
  "Find the position of the value separator colon in STR.
Returns the index of the colon, or nil if not found.

RFC 6350 §3.3 ABNF is unambiguous: the separator is the first
unquoted colon after the property name (parameter values are either
unquoted -- where they may contain `;:,' is forbidden -- or
double-quoted, where any of those characters are allowed).  The
previous heuristic that scored gaps between colons and sniffed for
URI-shaped values broke as soon as someone wrote a literal `tel:',
`urn:', or any custom scheme inside a parameter, and it picked the
wrong colon for `TYPE=spouse:urn:uuid:foo' under perfectly conformant
input.  Walking once and returning the first unquoted colon matches
the RFC and removes the heuristic surface entirely."
  (let ((i 0)
        (len (length str))
        (in-quotes nil)
        (result nil))
    (while (and (not result) (< i len))
      (let ((char (aref str i)))
        (cond
         ((eq char ?\")
          (setq in-quotes (not in-quotes)))
         ((and (eq char ?:) (not in-quotes))
          (setq result i))))
      (setq i (1+ i)))
    result))

(defun ecard--parse-property-line (line)
  "Parse a single vCard property LINE.
Returns a plist (:group GROUP :name NAME :parameters PARAMS :value VALUE).

The leading `group' (RFC 6350 §3.3 ABNF: `1*(ALPHA / DIGIT / \"-\")')
permits only letters, digits, and hyphen -- not underscore.  An
underscore must therefore be part of the property name itself, so
the parser recognises only `[a-zA-Z0-9-]+' as the optional group
prefix; this matches the spec and prevents `foo_bar.TEL' from being
misclassified as group `foo_bar' with property `TEL'."
  (unless (string-match "^\\(?:\\([a-zA-Z0-9-]+\\)\\.\\)?\\([^;:]+\\)\\(.*\\)$" line)
    (signal 'ecard-parse-error (list "Invalid property line" line)))

  (let* ((group (when-let ((g (match-string 1 line))) (downcase g)))  ; RFC 6350: groups are case-insensitive
         (name (upcase (match-string 2 line)))
         (remainder (match-string 3 line))  ; Everything after property name
         (param-string nil)
         (value-string nil)
         (parameters nil)
         (value nil))

    ;; Parse the remainder to find where parameters end and value begins
    ;; The value separator is the first unquoted colon
    (if (string-prefix-p ":" remainder)
        ;; No parameters, just :value
        (setq value-string (substring remainder 1))
      ;; Has parameters: ;params:value
      (if (string-prefix-p ";" remainder)
          (let* ((params-and-value (substring remainder 1))  ; Remove leading semicolon
                 (colon-pos (ecard--find-value-separator params-and-value)))
            (unless colon-pos
              (signal 'ecard-parse-error (list "No value separator colon found" line)))
            (setq param-string (substring params-and-value 0 colon-pos))
            (setq value-string (substring params-and-value (1+ colon-pos))))
        (signal 'ecard-parse-error (list "Invalid property line format" line))))

    ;; Parse parameters and unescape value
    (setq parameters (ecard--parse-parameters param-string))
    (setq value (ecard--unescape-value value-string))

    ;; Parse structured values for N, ADR, ORG, and GENDER (semicolon-separated components)
    (when (member name '("N" "ADR" "ORG" "GENDER"))
      (setq value (ecard--split-on-unescaped-semicolon value-string)))

    ;; Parse text-list values for CATEGORIES and NICKNAME (comma-separated components)
    (when (member name '("CATEGORIES" "NICKNAME"))
      (setq value (ecard--split-text-list value-string)))

    (list :group group
          :name name
          :parameters parameters
          :value value)))

(defun ecard--property-slot-name (prop-name)
  "Convert property name PROP-NAME to slot symbol.
E.g., \"TEL\" -> tel, \"CALADRURI\" -> caladruri."
  (intern (downcase prop-name)))

(defun ecard--is-cardinality-one-property-p (prop-name)
  "Return non-nil if PROP-NAME has cardinality *1 (at most one).
Per RFC 6350, these properties can appear at most once:
VERSION (exactly 1), N, BDAY, ANNIVERSARY, GENDER, REV, PRODID, UID, KIND."
  (member prop-name '("VERSION" "N" "BDAY" "ANNIVERSARY" "GENDER" "REV"
                      "PRODID" "UID" "KIND")))

(defun ecard--add-property-to-ecard (vc prop-plist)
  "Add property PROP-PLIST to ecard object VC.
PROP-PLIST is a plist from `ecard--parse-property-line'.
Enforces cardinality constraints for *1 properties."
  (let* ((name (plist-get prop-plist :name))
         (prop (ecard-property
                :group (plist-get prop-plist :group)
                :name name
                :parameters (plist-get prop-plist :parameters)
                :value (plist-get prop-plist :value))))

    ;; H-PERF-1: replace `(append xs (list y))' with `nconc'
    ;; (or `cons' for new alist entries).  The `append' pattern
    ;; copied the entire slot list per parsed line, making the
    ;; parser O(n^2) over the per-slot count.  100 EMAIL lines
    ;; allocated ~5000 cons cells before this fix.
    (cond
     ((string-prefix-p "X-" name)
      (let* ((extended (ecard-extended vc))
             (existing (assoc name extended)))
        (cond
         (existing
          (setcdr existing (nconc (cdr existing) (list prop))))
         (t
          (setf (ecard-extended vc)
                (cons (cons name (list prop)) extended))))))

     (t
      (let ((slot (ecard--property-slot-name name)))
        (when (ecard--slot-exists-p vc slot)
          (let ((current (ecard--slot-value vc slot)))
            (when (and (ecard--is-cardinality-one-property-p name)
                       current)
              (signal 'ecard-validation-error
                      (list (format "Property %s can appear at most once (cardinality *1)" name))))
            (ecard--set-slot-value vc slot
                                   (if current
                                       (nconc current (list prop))
                                     (list prop))))))))))

(defun ecard--fold-line (line)
  "Fold LINE at 75 octets per RFC 6350 §3.2.  Returns a list of lines.
H-PERF-2: previous version walked codepoints, called
`encode-coding-string' per character, and concat'd the running line --
all O(n^2).  A 5KB NOTE allocated ~12MB; an inline PHOTO data URI
(50-200KB) was catastrophic.  This rewrite walks once, accumulates
substring slices keyed on octet width via `string-bytes', and emits
continuation lines via the marker pattern -- still RFC compliant
(folds at 75 octets, never inside a UTF-8 sequence) but O(n)."
  (let* ((max-len 75)
         (octet-len (string-bytes line)))
    (if (<= octet-len max-len)
        (list line)
      (let ((parts nil)
            (current-start 0)
            (current-octets 0)
            (i 0)
            (n (length line)))
        (while (< i n)
          (let* ((ch (aref line i))
                 (ch-octets (string-bytes (string ch))))
            (when (and (> current-octets 0)
                       (> (+ current-octets ch-octets) max-len))
              (push (substring line current-start i) parts)
              (setq current-start i)
              (setq current-octets 0))
            (when (and (zerop current-octets) (> (length parts) 0))
              (push " " parts)
              (setq current-octets (+ current-octets 1)))
            (setq current-octets (+ current-octets ch-octets))
            (setq i (1+ i))))
        (when (< current-start n)
          (push (substring line current-start n) parts))
        (let ((lines nil)
              (current ""))
          (dolist (p (nreverse parts))
            (cond
             ((string= p " ")
              (push current lines)
              (setq current " "))
             (t
              (setq current (concat current p)))))
          (when (> (length current) 0)
            (push current lines))
          (nreverse lines))))))

(defun ecard--format-property (prop)
  "Format ecard property PROP into a vCard line (without folding).

Dispatches on the property's value type per RFC 6350 §6 so that:

* TEXT values get only the §3.4 escapes (`\\\\', `\\,', `\\n');
* TEXT-LIST values join components with `,' applying TEXT escapes per
  component (so a literal `,' inside one CATEGORIES entry survives);
* COMPOUND values join components with `;' applying TEXT+`\\;' escapes
  inside each component (matching the §3.4 rule that `;' is reserved
  only as a component separator);
* URI/date/timestamp/integer/float/utc-offset/boolean/language-tag
  values are emitted verbatim, since the RFC explicitly forbids
  escaping outside TEXT.

A `VALUE=' parameter (§5.2) overrides the default type when present."
  (let* ((group (ecard-property-group prop))
         (name (ecard-property-name prop))
         (parameters (ecard-property-parameters prop))
         (value (ecard-property-value prop))
         (param-str (ecard--format-parameters parameters))
         (type (ecard--property-value-type prop))
         (value-str
          (cond
           ((null value) "")
           ((listp value)
            (cond
             ((eq type 'text-list)
              (mapconcat #'ecard--escape-text value ","))
             ((eq type 'compound)
              (mapconcat (lambda (component)
                           (cond
                            ((null component) "")
                            ((listp component)
                             ;; Sub-components inside a structured component
                             ;; (e.g. ADR street array) join on `,' as TEXT.
                             (mapconcat #'ecard--escape-text component ","))
                            (t (ecard--escape-component component))))
                         value ";"))
             (t
              ;; Unknown list type for a non-list-typed property:
              ;; treat as compound to preserve original behavior.
              (mapconcat #'ecard--escape-component value ";"))))
           (t (ecard--format-scalar-value prop value type)))))

    (concat (if group (concat group ".") "")
            name
            (if (not (string-empty-p param-str)) (concat ";" param-str) "")
            ":"
            value-str)))

(defun ecard--serialize-properties (props)
  "Serialize PROPS (list of ecard-property structs) into vCard lines.
Returns the list of (already-folded) physical lines, in order.

H-PERF-7: the previous loop did `(setq lines (append lines (...)))'
once per property -- O(n^2) over property count.  A 1000-property
card did ~5M cons-cell copies for one serialize; multiget over a
hundred cards made the cost obvious.  Use push-then-nreverse."
  (let ((lines nil))
    (dolist (prop props)
      (let ((line (ecard--format-property prop)))
        (dolist (folded (ecard--fold-line line))
          (push folded lines))))
    (nreverse lines)))

;;; Public API

(defun ecard--validate-pref-parameters (vc)
  "Validate PREF parameter values are integers 1-100.
VC is the ecard object to validate.
Signals `ecard-validation-error' if any PREF value is out of range."
  (dolist (slot '(fn n nickname photo bday anniversary gender adr tel email
                     impp lang geo tz title role logo org member related
                     categories note prodid rev sound uid clientpidmap url
                     key fburl caladruri caluri source kind xml))
    (let ((props (ecard--slot-value vc slot)))
      (dolist (prop props)
        (let ((params (ecard-property-parameters prop)))
          (when params
            (let ((pref-param (assoc "PREF" params)))
              (when pref-param
                (let* ((pref-value (cdr pref-param))
                       ;; Parse as number and check if it's a valid integer in range
                       (pref-num (ignore-errors (string-to-number pref-value)))
                       (pref-int (and pref-num (truncate pref-num))))
                  (unless (and pref-int
                               (= pref-num pref-int)  ; Ensure it's actually an integer, not a float
                               (>= pref-int 1)
                               (<= pref-int 100))
                    (signal 'ecard-validation-error
                            (list (format "PREF parameter must be integer 1-100, got: %s"
                                          pref-value)))))))))))))

(defun ecard--validate-ecard (vc)
  "Validate required properties for ecard object VC.
Signals `ecard-validation-error' if validation fails."
  ;; Validate required properties
  (unless (ecard-version vc)
    (signal 'ecard-validation-error '("Missing VERSION property")))

  (let ((fn-props (ecard-fn vc)))
    (unless fn-props
      (signal 'ecard-validation-error '("Missing FN (formatted name) property")))
    ;; Validate FN is not empty
    (let* ((fn-prop (car fn-props))
           (fn-value (when fn-prop (ecard-property-value fn-prop))))
      (when (or (null fn-value)
                (and (stringp fn-value) (string-empty-p fn-value)))
        (signal 'ecard-validation-error '("FN (formatted name) property cannot be empty")))))

  ;; Validate VERSION is 4.0
  (let ((version-prop (car (ecard-version vc))))
    (unless (and version-prop
                 (string= (ecard-property-value version-prop) "4.0"))
      (signal 'ecard-validation-error
              (list "Unsupported VERSION"
                    (if version-prop (ecard-property-value version-prop) "nil")))))

  ;; Validate KIND value if present
  (let ((kind-props (ecard-kind vc)))
    (when kind-props
      (let* ((kind-prop (car kind-props))
             (kind-value (downcase (ecard-property-value kind-prop))))
        (unless (member kind-value '("individual" "group" "org" "location"))
          (signal 'ecard-validation-error
                  (list (format "Invalid KIND value: %s (must be individual, group, org, or location)"
                                (ecard-property-value kind-prop))))))))

  ;; Validate MEMBER/KIND relationship
  (let ((member-props (ecard-member vc))
        (kind-props (ecard-kind vc)))
    (when (and member-props
               (or (null kind-props)
                   (not (string= (downcase (ecard-property-value (car kind-props))) "group"))))
      (signal 'ecard-validation-error
              '("MEMBER property requires KIND to be 'group'"))))

  ;; Validate PREF parameter ranges across all properties
  (ecard--validate-pref-parameters vc))

;;;###autoload
(defun ecard-parse-multiple (text)
  "Parse vCard TEXT into a list of ecard objects.
TEXT can contain one or more vCard 4.0 records.
Returns a list of ecard objects, even if only one vCard is present.
Signals `ecard-parse-error' if parsing fails.
Signals `ecard-validation-error' if required properties are missing.

DoS Protection:
- Maximum property value length: 10000 characters
- Maximum properties per vCard: 1000"
  (let* ((lines (ecard--unfold-lines text))
         (vcards nil)
         (current-vc nil)
         (in-ecard nil)
         (property-count 0)
         (first-property-seen nil)
         (max-property-count 1000)
         (max-value-length 10000))

    (dolist (line lines)
      (cond
       ;; H-CORE-6 / H-CORE-7: property names are case-insensitive per
       ;; RFC 6350 §3.3, and BEGIN/END must be anchored at end-of-line
       ;; so `BEGIN:VCARDxxx' (or trailing junk) is rejected as garbage
       ;; rather than silently treated as a delimiter.  Trailing
       ;; whitespace from broken serializers (BlackBerry exports) is
       ;; tolerated.
       ((let ((case-fold-search t))
          (string-match-p "\\`BEGIN:VCARD[ \t\r]*\\'" line))
        (when in-ecard
          (signal 'ecard-parse-error '("Nested BEGIN:VCARD not allowed")))
        (setq in-ecard t)
        (setq current-vc (ecard))
        (setq property-count 0)
        (setq first-property-seen nil))

       ((let ((case-fold-search t))
          (string-match-p "\\`END:VCARD[ \t\r]*\\'" line))
        (unless in-ecard
          (signal 'ecard-parse-error '("END:VCARD without BEGIN:VCARD")))
        (setq in-ecard nil)
        (ecard--validate-ecard current-vc)
        (push current-vc vcards)
        (setq current-vc nil))

       (in-ecard
        ;; Skip empty or whitespace-only lines
        (unless (string-match-p "^[ \t]*$" line)
          ;; Skip lines with binary data (C0 control characters).
          ;; Only reject actual controls; do NOT reject bytes 0x80-0x9F
          ;; which are valid UTF-8 continuation/lead bytes.
          (unless (string-match-p "[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]" line)
            ;; DoS protection: limit property count
            (when (>= property-count max-property-count)
              (signal 'ecard-validation-error
                      (list (format "Too many properties (max %d allowed for DoS protection)"
                                    max-property-count))))
            (setq property-count (1+ property-count))

            (let* ((prop-plist (ecard--parse-property-line line))
                   (prop-name (plist-get prop-plist :name))
                   (prop-value (plist-get prop-plist :value)))

              ;; DoS protection: limit property value length
              (let ((value-length (if (listp prop-value)
                                      (apply #'+ (mapcar #'length prop-value))
                                    (length prop-value))))
                (when (> value-length max-value-length)
                  (signal 'ecard-validation-error
                          (list (format "Property value too long (%d chars, max %d allowed for DoS protection)"
                                        value-length max-value-length)))))

              ;; Validate VERSION is the first property after BEGIN.
              ;; Property names are case-insensitive per RFC 6350 §3.3.
              (unless first-property-seen
                (setq first-property-seen t)
                (unless (and prop-name (string= (upcase prop-name) "VERSION"))
                  (signal 'ecard-validation-error
                          (list (format "VERSION must be the first property after BEGIN:VCARD, got %s"
                                        prop-name)))))

              (ecard--add-property-to-ecard current-vc prop-plist)))))))

    (when in-ecard
      (signal 'ecard-parse-error '("Missing END:VCARD")))

    (nreverse vcards)))

;;;###autoload
(defun ecard-parse (text)
  "Parse vCard TEXT into a ecard object or list of ecard objects.
TEXT should contain one or more complete vCard 4.0 records.

If TEXT contains a single vCard, returns a single ecard object.
If TEXT contains multiple vCards, returns a list of ecard objects.
If TEXT contains no vCards, signals an error.

Signals `ecard-parse-error' if parsing fails.
Signals `ecard-validation-error' if required properties are missing.

For explicit control over return type, use `ecard-parse-multiple'
which always returns a list."
  (let ((vcards (ecard-parse-multiple text)))
    (cond
     ((= (length vcards) 0)
      (signal 'ecard-parse-error '("No vCards found in input")))
     ((= (length vcards) 1)
      (car vcards))
     (t
      vcards))))

;;;###autoload
(defun ecard-parse-file-multiple (filename)
  "Parse vCard from FILENAME and return list of ecard objects.
Always returns a list, even if only one vCard is present.
Signals `ecard-parse-error' if parsing fails."
  (with-temp-buffer
    (insert-file-contents filename)
    (ecard-parse-multiple (buffer-string))))

;;;###autoload
(defun ecard-parse-file (filename)
  "Parse vCard from FILENAME and return ecard object or list.
If FILENAME contains a single vCard, returns a single ecard object.
If FILENAME contains multiple vCards, returns a list of ecard objects.
Signals `ecard-parse-error' if parsing fails.

For explicit control over return type, use `ecard-parse-file-multiple'
which always returns a list."
  (with-temp-buffer
    (insert-file-contents filename)
    (ecard-parse (buffer-string))))

;;;###autoload
(defun ecard-parse-buffer-multiple ()
  "Parse vCard from current buffer and return list of ecard objects.
Always returns a list, even if only one vCard is present.
Signals `ecard-parse-error' if parsing fails."
  (ecard-parse-multiple (buffer-string)))

;;;###autoload
(defun ecard-parse-buffer ()
  "Parse vCard from current buffer and return ecard object or list.
If buffer contains a single vCard, returns a single ecard object.
If buffer contains multiple vCards, returns a list of ecard objects.
Signals `ecard-parse-error' if parsing fails.

For explicit control over return type, use `ecard-parse-buffer-multiple'
which always returns a list."
  (ecard-parse (buffer-string)))

;;;###autoload
(defun ecard-serialize (vc)
  "Serialize ecard object VC to vCard 4.0 text string.
Returns a properly formatted and folded vCard string."
  (let ((lines '("BEGIN:VCARD" "VERSION:4.0")))

    ;; Serialize all properties in defined order
    (dolist (slot '(source kind xml fn n nickname photo bday anniversary gender
                           adr tel email impp lang geo tz title role logo org member related
                           categories note prodid rev sound uid clientpidmap url
                           key fburl caladruri caluri))
      (let ((props (ecard--slot-value vc slot)))
        (when props
          (setq lines (append lines (ecard--serialize-properties props))))))

    ;; Serialize extended properties
    (let ((extended (ecard-extended vc)))
      (dolist (entry extended)
        (let ((props (cdr entry)))
          (setq lines (append lines (ecard--serialize-properties props))))))

    ;; Add END:VCARD
    (setq lines (append lines '("END:VCARD")))

    ;; Join with CRLF as per RFC 6350
    (mapconcat #'identity lines "\r\n")))

;;;###autoload
(defun ecard-serialize-multiple (vcards)
  "Serialize list of ecard objects VCARDS to vCard 4.0 text string.
Each vCard is separated by a newline.
Returns a properly formatted and folded vCard string."
  (mapconcat #'ecard-serialize vcards "\r\n"))

;;;###autoload
(defun ecard-write-file (vc filename)
  "Write ecard object VC to FILENAME.
Creates or overwrites FILENAME with serialized vCard."
  (with-temp-buffer
    (insert (ecard-serialize vc))
    (write-region (point-min) (point-max) filename)))

;;;###autoload
(defun ecard-create (&rest args)
  "Create a new ecard object with properties from ARGS.
ARGS is a plist of property keywords and values.

Supported keywords:
  :fn STRING - Formatted name (required)
  :n LIST - Structured name (family given additional prefix suffix)
  :email STRING-OR-LIST - Email address(es)
  :tel STRING-OR-LIST - Telephone number(s)
  :adr LIST-OR-LISTS - Address(es)
  :org STRING - Organization
  :title STRING - Job title
  :role STRING - Role
  :url STRING - URL
  :note STRING - Note
  :uid STRING - Unique identifier
  :bday STRING - Birthday
  :anniversary STRING - Anniversary
  :gender STRING - Gender
  :nickname STRING - Nickname
  :categories STRING-OR-LIST - Categories
  :geo STRING - Geographical position
  :tz STRING - Time zone
  :photo STRING - Photo data
  :logo STRING - Logo data
  :sound STRING - Sound data
  :key STRING - Public key
  :rev STRING - Revision timestamp
  :prodid STRING - Product ID
  :kind STRING - Kind (individual, group, org, location)
  :source STRING - Source

Example:
  (ecard-create :fn \"John Doe\"
                :email \"john@example.com\"
                :tel \"+1-555-1234\"
                :org \"Example Corp\")"

  (let ((vc (ecard))
        (fn (plist-get args :fn))
        (n (plist-get args :n))
        (email (plist-get args :email))
        (tel (plist-get args :tel))
        (adr (plist-get args :adr))
        (org (plist-get args :org))
        (title (plist-get args :title))
        (role (plist-get args :role))
        (url (plist-get args :url))
        (note (plist-get args :note))
        (uid (plist-get args :uid))
        (bday (plist-get args :bday))
        (anniversary (plist-get args :anniversary))
        (gender (plist-get args :gender))
        (nickname (plist-get args :nickname))
        (categories (plist-get args :categories))
        (geo (plist-get args :geo))
        (tz (plist-get args :tz))
        (photo (plist-get args :photo))
        (logo (plist-get args :logo))
        (sound (plist-get args :sound))
        (key (plist-get args :key))
        (rev (plist-get args :rev))
        (prodid (plist-get args :prodid))
        (kind (plist-get args :kind))
        (source (plist-get args :source)))

    ;; Set VERSION:4.0
    (setf (ecard-version vc) (list (ecard-property :name "VERSION" :value "4.0")))

    ;; Helper macro to add simple properties
    (cl-macrolet ((add-prop (slot-name value)
                    `(when ,value
                       (setf (,(intern (concat "ecard-" (symbol-name slot-name))) vc)
                             (if (listp ,value)
                                 (mapcar (lambda (v)
                                           (ecard-property
                                            :name (upcase (symbol-name ',slot-name))
                                            :value v))
                                         ,value)
                               (list (ecard-property
                                      :name (upcase (symbol-name ',slot-name))
                                      :value ,value)))))))

      ;; Add all properties
      (add-prop fn fn)
      (add-prop email email)
      (add-prop tel tel)
      (add-prop title title)
      (add-prop role role)
      (add-prop url url)
      (add-prop note note)
      (add-prop uid uid)
      (add-prop bday bday)
      (add-prop anniversary anniversary)
      (add-prop gender gender)
      (add-prop nickname nickname)
      (add-prop categories categories)
      (add-prop geo geo)
      (add-prop tz tz)
      (add-prop photo photo)
      (add-prop logo logo)
      (add-prop sound sound)
      (add-prop key key)
      (add-prop rev rev)
      (add-prop prodid prodid)
      (add-prop kind kind)
      (add-prop source source))

    ;; Handle N (structured name) - can be a list
    (when n
      (setf (ecard-n vc) (list (ecard-property :name "N" :value n))))

    ;; Handle ORG (structured organization) - convert string to list
    (when org
      (setf (ecard-org vc) (list (ecard-property :name "ORG"
                                                 :value (if (listp org) org (list org))))))

    ;; Handle GENDER (structured) - convert string to list
    (when gender
      (setf (ecard-gender vc) (list (ecard-property :name "GENDER"
                                                    :value (if (listp gender) gender (list gender))))))

    ;; Handle ADR (structured address) - can be list of lists
    (when adr
      (setf (ecard-adr vc)
            (if (and (listp adr) (listp (car adr)) (stringp (car (car adr))))
                ;; List of addresses
                (mapcar (lambda (a) (ecard-property :name "ADR" :value a)) adr)
              ;; Single address
              (list (ecard-property :name "ADR" :value adr)))))

    ;; Validate FN is present
    (unless (ecard-fn vc)
      (signal 'ecard-validation-error '("FN (formatted name) is required")))

    vc))

;;; Helper functions for property access

(defun ecard-get-property-values (vc property-name)
  "Get all values for PROPERTY-NAME from ecard object VC.
Returns list of values (strings or lists for structured properties).
PROPERTY-NAME should be a lowercase symbol (e.g., \\='fn, \\='email)."
  (let ((props (ecard--slot-value vc property-name)))
    (mapcar (lambda (prop) (ecard-property-value prop)) props)))

(defun ecard-get-property-value (vc property-name)
  "Get first value for PROPERTY-NAME from ecard object VC.
Returns string or list for structured properties, or nil if not found.
PROPERTY-NAME should be a lowercase symbol (e.g., \\='fn, \\='email)."
  (let ((props (ecard--slot-value vc property-name)))
    (when props
      (ecard-property-value (car props)))))

(defun ecard-set-property (vc property-name value &optional parameters group)
  "Set PROPERTY-NAME in ecard object VC to VALUE.
Replaces all existing values for this property.
PROPERTY-NAME should be a lowercase symbol (e.g., \\='fn, \\='email).
VALUE is a string or list (for structured properties).
Optional PARAMETERS is an alist of property parameters.
Optional GROUP is the property group string."
  (let ((prop (ecard-property
               :name (upcase (symbol-name property-name))
               :value value
               :parameters parameters
               :group group)))
    (ecard--set-slot-value vc property-name (list prop))))

(defun ecard-add-property (vc property-name value &optional parameters group)
  "Add PROPERTY-NAME to ecard object VC with VALUE.
Appends to existing values for this property.
PROPERTY-NAME should be a lowercase symbol (e.g., \\='fn, \\='email).
VALUE is a string or list (for structured properties).
Optional PARAMETERS is an alist of property parameters.
Optional GROUP is the property group string."
  (let ((prop (ecard-property
               :name (upcase (symbol-name property-name))
               :value value
               :parameters parameters
               :group group))
        (existing (ecard--slot-value vc property-name)))
    (ecard--set-slot-value vc property-name (append existing (list prop)))))

(provide 'ecard)
;;; ecard.el ends here
