;;; ecard-org.el --- Bidirectional conversion between Org-mode and vCard -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Free Software Foundation, Inc.

;; Author: Claude Code
;; Keywords: contact, ecard, org
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1") (org "9.0"))

;; This file is part of emacs-ecard.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This module provides bidirectional conversion between Org-mode contact
;; entries and vCard objects, compatible with org-contacts format.
;;
;; Features:
;; - Convert Org entries to vCard objects and vice versa
;; - Export contacts to .vcf files (buffer, region, subtree)
;; - Import vCards from files into Org buffers
;; - Configurable property mappings
;; - Support for structured properties (ORG, ADR, N)
;; - Support for parameterized properties (EMAIL_HOME, PHONE_WORK)
;; - org-contacts compatible property naming
;;
;; Usage:
;;
;; Export contacts from Org to vCard:
;;   M-x ecard-org-export-buffer  ; Export all contacts
;;   M-x ecard-org-export-region  ; Export region
;;   M-x ecard-org-export-subtree ; Export subtree
;;
;; Import vCards to Org:
;;   M-x ecard-org-import-file    ; Import from .vcf file
;;
;; Programmatic usage:
;;   (ecard-org-entry-to-ecard)         ; Convert current entry
;;   (ecard-org-buffer-to-vcards)       ; Get all contacts as vcards
;;   (ecard-org-ecard-to-entry vc)      ; Convert ecard to Org string
;;
;; Org Entry Format (org-contacts compatible):
;;
;;   * John Doe
;;   :PROPERTIES:
;;   :VCARD: t
;;   :EMAIL: john@example.com
;;   :EMAIL_WORK: john.doe@company.com
;;   :MOBILE: +1-555-123-4567
;;   :PHONE_WORK: +1-555-987-6543
;;   :ORG: Example Corporation;Engineering Department
;;   :TITLE: Senior Software Engineer
;;   :BDAY: 1990-05-15
;;   :URL: https://johndoe.example.com
;;   :NOTE: Met at conference 2024
;;   :CATEGORIES: colleague,tech,friend
;;   :END:

;;; Code:

(require 'org)
(require 'ecard)
(require 'ecard-compat)
(require 'cl-lib)
(require 'seq)

;;; Customization

(defgroup ecard-org nil
  "Integration between vCard and Org-mode."
  :group 'org
  :group 'ecard
  :prefix "ecard-org-")

(defcustom ecard-org-property-mappings
  '(("ID" uid nil)
    ("EMAIL" email nil)
    ("EMAIL_HOME" email (("TYPE" . "home")))
    ("EMAIL_WORK" email (("TYPE" . "work")))
    ("PHONE" tel (("TYPE" . "voice")))
    ("MOBILE" tel (("TYPE" . "cell")))
    ("PHONE_WORK" tel (("TYPE" . "work,voice")))
    ("PHONE_HOME" tel (("TYPE" . "home,voice")))
    ("FAX" tel (("TYPE" . "fax")))
    ("FAX_WORK" tel (("TYPE" . "work,fax")))
    ("ADDRESS" adr nil)
    ("ADDRESS_HOME" adr (("TYPE" . "home")))
    ("ADDRESS_WORK" adr (("TYPE" . "work")))
    ("ORG" org nil)
    ("TITLE" title nil)
    ("ROLE" role nil)
    ("URL" url nil)
    ("NOTE" note nil)
    ("BDAY" bday nil)
    ("NICKNAME" nickname nil)
    ("ANNIVERSARY" anniversary nil)
    ("REV" rev nil)
    ("CATEGORIES" categories nil)
    ("LOCATION" geo nil))
  "Mapping between Org properties and vCard properties.

Each entry is a list: (ORG-PROPERTY VCARD-SLOT PARAMETERS)

ORG-PROPERTY: String name of the Org property (e.g., \"EMAIL_HOME\")
VCARD-SLOT: Symbol for the vCard property slot (e.g., email)
PARAMETERS: Alist of vCard parameters to match/set
            (e.g., ((\"TYPE\" . \"home\"))) or nil for no parameters.

Properties are processed in order, allowing multiple mappings
for the same vCard slot with different parameters."
  :type '(repeat (list (string :tag "Org Property")
                       (symbol :tag "vCard Slot")
                       (choice (const :tag "No Parameters" nil)
                               (alist :tag "Parameters"
                                      :key-type string
                                      :value-type string))))
  :group 'ecard-org)

(defcustom ecard-org-auto-mark-contacts t
  "Automatically add VCARD property when importing contacts.
When non-nil, imported contacts get :VCARD: t property to mark
them as contacts for easy identification."
  :type 'boolean
  :group 'ecard-org)

(defcustom ecard-org-export-unknown-properties nil
  "Export Org properties without vCard mappings as X-* properties.
When non-nil, unmapped Org properties become X-ORG-PROPERTY in
the exported vCard."
  :type 'boolean
  :group 'ecard-org)

(defcustom ecard-org-import-unmapped-properties t
  "Import vCard properties without Org mappings.
When non-nil, unmapped vCard properties are stored as uppercase
Org properties."
  :type 'boolean
  :group 'ecard-org)

(defcustom ecard-org-require-ecard-property t
  "Require VCARD property to identify contacts.
When non-nil, only entries with :VCARD: t are considered contacts.
When nil, entries with contact-like properties are auto-detected."
  :type 'boolean
  :group 'ecard-org)

(defcustom ecard-org-auto-generate-uid t
  "When non-nil, ensure every exported Org contact has a stable UID.
On Org-to-vCard conversion, if the entry has no `:ID:' property and
no UID property already set, `org-id-get-create' is invoked so the
heading gains a permanent identifier (and the resulting vCard has a
matching UID:urn:uuid:... line).  Without an ID, every export-import
round-trip produces a brand-new UID and downstream consumers see the
same person twice (H-ORG-8).  Set to nil to leave entries untouched."
  :type 'boolean
  :group 'ecard-org)

(defcustom ecard-org-inherit-properties nil
  "When non-nil, look up Org properties with inheritance.
Org allows a parent heading to provide values that child headings
\"inherit\" via `org-use-property-inheritance'.  Without this option
contact detection looks only at the entry's own drawer; with it,
inherited values count too.  The default of nil mirrors the
historical behaviour and avoids accidentally treating any sub-heading
of a contact entry as a separate contact (H-ORG-18)."
  :type 'boolean
  :group 'ecard-org)

;;; Internal Helper Functions

(defun ecard-org--vcard-property-truthy-p ()
  "Return non-nil if the current entry has a truthy `:VCARD:' property.
The Org property store always returns a string when a property is
set, so a literal `:VCARD: nil' (or `false', `no', `off', `0', or
the empty string) registered as truthy under the previous
implementation.  This helper interprets the value the same way most
configuration languages do, so that explicitly disabling the marker
keeps the entry out of the contact set."
  (when-let ((v (org-entry-get nil "VCARD" ecard-org-inherit-properties)))
    (let ((trimmed (string-trim v)))
      (and (not (string-empty-p trimmed))
           (not (member (downcase trimmed)
                        '("nil" "false" "no" "off" "0")))))))

(defun ecard-org--is-contact-p ()
  "Return t if current Org entry is a contact.
Checks for explicit VCARD property or uses auto-detection based
on `ecard-org-require-ecard-property'.

The VCARD property is interpreted truthy/falsy: a literal `:VCARD:
nil', `:VCARD: false', `:VCARD: 0', or an empty value disables the
marker (H-ORG-5).  Property inheritance is governed by
`ecard-org-inherit-properties' (H-ORG-18)."
  (if ecard-org-require-ecard-property
      (ecard-org--vcard-property-truthy-p)
    (or (ecard-org--vcard-property-truthy-p)
        (ecard-org--looks-like-contact-p))))

(defun ecard-org--looks-like-contact-p ()
  "Return t if entry has contact-like properties.
Used for auto-detection when `ecard-org-require-ecard-property' is nil."
  (let ((properties (org-entry-properties)))
    (seq-some (lambda (mapping)
                (assoc (car mapping) properties))
              ecard-org-property-mappings)))

(defun ecard-org--type-values (s)
  "Split a comma-separated TYPE parameter string S into a token set.
Returns a list of lower-cased token strings, with empty/whitespace
entries removed.  Tokens are returned without any implied ordering."
  (mapcar #'downcase
          (split-string (or s "") "[ \t]*,[ \t]*" t "[ \t]+")))

(defun ecard-org--params-match-p (params target-params)
  "Return t if PARAMS satisfy every constraint in TARGET-PARAMS.
Both are alists of parameter name to value.  A nil TARGET-PARAMS
matches any input.

Matching is per-parameter:

  * If the target parameter is named \"TYPE\", actual and target
    values are split on `,' and compared as sets.  All target tokens
    must appear in the actual TYPE list, but extra tokens such as
    PREF do not block a match.  This avoids the previous failure
    mode where vCard `EMAIL;TYPE=home,pref' silently failed every
    mapping.

  * Otherwise the actual value must equal the target value
    case-insensitively."
  (if (null target-params)
      t
    (cl-every
     (lambda (target-pair)
       (let* ((param-name (car target-pair))
              (target-value (cdr target-pair))
              (actual-value (cdr (assoc param-name params))))
         (cond
          ((null actual-value) nil)
          ((and (stringp param-name)
                (string-equal (upcase param-name) "TYPE"))
           (let ((target-tokens (ecard-org--type-values target-value))
                 (actual-tokens (ecard-org--type-values actual-value)))
             (cl-every (lambda (tok) (member tok actual-tokens))
                       target-tokens)))
          (t
           (string= (downcase actual-value)
                    (downcase target-value))))))
     target-params)))

(defun ecard-org--mapping-specificity (target-params)
  "Return a numeric specificity score for TARGET-PARAMS.
A nil target (the catch-all mapping) scores 0, so a more specific
match always beats a generic fallback.  Otherwise the score is the
number of TYPE tokens plus the number of non-TYPE constraints."
  (if (null target-params)
      0
    (apply
     #'+
     (mapcar
      (lambda (pair)
        (cond
         ((and (stringp (car pair))
               (string-equal (upcase (car pair)) "TYPE"))
          (max 1 (length (ecard-org--type-values (cdr pair)))))
         (t 1)))
      target-params))))

(defun ecard-org--find-org-prop-for-ecard-prop (ecard-slot params)
  "Find Org property name for VCARD-SLOT with PARAMS.
Returns the most specific matching Org property name.  Specificity
is defined by `ecard-org--mapping-specificity': mappings that
constrain more parameters or more TYPE tokens beat mappings that
constrain fewer.  Ties are broken by the order in which mappings
appear in `ecard-org-property-mappings'.  Returns nil when no
mapping matches."
  (let ((best nil)
        (best-score -1))
    (cl-loop for (org-prop slot target-params) in ecard-org-property-mappings
             when (and (eq slot ecard-slot)
                       (ecard-org--params-match-p params target-params))
             do (let ((score (ecard-org--mapping-specificity target-params)))
                  (when (> score best-score)
                    (setq best org-prop
                          best-score score))))
    best))

(defun ecard-org--date-slot-p (ecard-slot)
  "Return non-nil when ECARD-SLOT is a date-typed property (BDAY, etc.)."
  (memq ecard-slot '(bday anniversary deathdate)))

(defun ecard-org--rev-slot-p (ecard-slot)
  "Return non-nil when ECARD-SLOT is REV (full timestamp)."
  (eq ecard-slot 'rev))

(defun ecard-org--date-org-to-vcard (value)
  "Convert an Org date string VALUE to a vCard date-and-or-time form.
Accepts loose Org variants (`<1990-05-15 Wed>', `[1990-05-15]',
`1990-05-15') and the already-RFC forms (`19900515', `--0515').
Returns the canonical YYYYMMDD on success or VALUE verbatim if the
input cannot be understood (H-ORG-9)."
  (when value
    (let ((s (string-trim value)))
      (cond
       ((string-match-p "\\`[0-9]\\{8\\}\\'" s) s)
       ((string-match-p "\\`--[0-9]\\{4\\}\\'" s) s)
       ((string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}\\'" s) s)
       (t
        (condition-case nil
            (format-time-string "%Y%m%d" (org-time-string-to-time s))
          (error s)))))))

(defun ecard-org--date-vcard-to-org (value)
  "Convert a vCard date VALUE to an Org-friendly ISO string.
Recognises YYYYMMDD, YYYY-MM-DD, and the RFC partial form --MMDD;
falls back to VALUE verbatim for anything else (H-ORG-9)."
  (when value
    (let ((s (string-trim value)))
      (cond
       ((string-match "\\`\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\'" s)
        (format "%s-%s-%s"
                (match-string 1 s)
                (match-string 2 s)
                (match-string 3 s)))
       ((string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" s) s)
       ((string-match-p "\\`--[0-9]\\{4\\}\\'" s) s)
       (t s)))))

(defun ecard-org--rev-org-to-vcard (value)
  "Convert an Org timestamp VALUE to RFC 6350 timestamp form.
Returns YYYYMMDDTHHMMSSZ on success, VALUE verbatim otherwise."
  (when value
    (let ((s (string-trim value)))
      (cond
       ((string-match-p
         "\\`[0-9]\\{8\\}T[0-9]\\{6\\}\\(?:Z\\|[-+][0-9]\\{4\\}\\)\\'"
         s)
        s)
       (t
        (condition-case nil
            (format-time-string "%Y%m%dT%H%M%SZ"
                                (org-time-string-to-time s) t)
          (error s)))))))

(defun ecard-org--location-org-to-vcard (value)
  "Convert an Org `:LOCATION:' value to a vCard GEO value.
RFC 6350 §6.5.2 requires GEO to be a `geo:lat,lon' URI.  Free text
location strings are not valid GEO; we return nil so the caller can
route them elsewhere.  Bare `lat,lon' is upgraded to `geo:lat,lon'
for convenience (H-ORG-10)."
  (when (stringp value)
    (let ((s (string-trim value)))
      (cond
       ((string-empty-p s) nil)
       ((string-prefix-p "geo:" s t) s)
       ((string-match-p "\\`-?[0-9]+\\(?:\\.[0-9]+\\)?,-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:,-?[0-9]+\\(?:\\.[0-9]+\\)?\\)?\\'"
                        s)
        (concat "geo:" s))
       (t nil)))))

(defun ecard-org--pad-components (components target)
  "Return COMPONENTS padded with empty strings to length TARGET.
COMPONENTS longer than TARGET are returned unchanged so user data
is never silently dropped (H-ORG-15)."
  (if (>= (length components) target)
      components
    (append components
            (make-list (- target (length components)) ""))))

(defun ecard-org--format-ecard-value (value ecard-slot)
  "Format VALUE for vCard property VCARD-SLOT for Org consumption.
Handles structured properties (lists) and text-list properties.
For UID, strips the `urn:uuid:' prefix.  For BDAY/ANNIVERSARY/
DEATHDATE, presents the value in the friendlier YYYY-MM-DD form
(H-ORG-9).  For N/ADR, pads to the canonical component count so
trailing empty fields survive a round-trip (H-ORG-15)."
  (cond
   ;; UID - strip urn:uuid: prefix for Org ID property
   ((eq ecard-slot 'uid)
    (let ((str (if (stringp value) value (format "%s" value))))
      (if (string-prefix-p "urn:uuid:" str)
          (substring str 9)  ; Remove "urn:uuid:" prefix
        str)))
   ;; Date-typed properties: show in friendly ISO form for Org.
   ((and (stringp value) (ecard-org--date-slot-p ecard-slot))
    (or (ecard-org--date-vcard-to-org value) value))
   ;; List values - structured properties use semicolon.  Pad N/ADR
   ;; to their RFC component count so trailing empty fields survive.
   ((and (listp value)
         (member ecard-slot '(org adr n)))
    (let* ((target (cond ((eq ecard-slot 'n) 5)
                         ((eq ecard-slot 'adr) 7)
                         (t (length value))))
           (padded (ecard-org--pad-components value target)))
      (mapconcat (lambda (component)
                   (if (stringp component) component (format "%s" component)))
                 padded ";")))
   ;; List values - text-list properties use comma
   ((and (listp value)
         (member ecard-slot '(categories nickname)))
    (mapconcat #'identity value ","))
   ;; Simple string values
   (t (if (stringp value) value (format "%s" value)))))

(defun ecard-org--parse-org-value (value ecard-slot)
  "Parse Org property VALUE for VCARD-SLOT.
Slot-aware conversions:

  * UID gets the `urn:uuid:' prefix when missing.
  * BDAY/ANNIVERSARY/DEATHDATE accept Org or RFC date forms; output
    is canonical RFC 6350 §4.3.1 YYYYMMDD (H-ORG-9).
  * REV is normalised to the RFC timestamp form.
  * GEO accepts `geo:' URIs verbatim or bare `lat,lon'; free text
    is rejected (returns nil) so the caller can drop the value
    rather than emit a malformed GEO line (H-ORG-10).
  * N is split on `;' without OMIT-NULLS so empty trailing
    components survive, then padded to 5 fields (H-ORG-15).
  * ADR is split on `;' without OMIT-NULLS so the 7-component
    layout (PO box, ext, street, locality, region, postcode,
    country) is preserved on round-trip even if some fields are
    empty (H-ORG-15).
  * ORG is split on `;'.  Text-list (CATEGORIES, NICKNAME) split on `,'."
  (cond
   ((eq ecard-slot 'uid)
    (if (string-prefix-p "urn:uuid:" value)
        value
      (concat "urn:uuid:" value)))
   ((ecard-org--date-slot-p ecard-slot)
    (ecard-org--date-org-to-vcard value))
   ((ecard-org--rev-slot-p ecard-slot)
    (ecard-org--rev-org-to-vcard value))
   ((eq ecard-slot 'geo)
    (ecard-org--location-org-to-vcard value))
   ((eq ecard-slot 'n)
    (ecard-org--pad-components (split-string value ";") 5))
   ((eq ecard-slot 'adr)
    (ecard-org--pad-components (split-string value ";") 7))
   ((eq ecard-slot 'org)
    (split-string value ";" t))
   ((member ecard-slot '(categories nickname))
    (split-string value "," t "[ \t]+"))
   (t value)))

(defun ecard-org--get-reverse-mappings ()
  "Return alist mapping vCard slots to lists of (org-prop params) pairs.
Used for efficient vCard to Org conversion."
  (let ((result '()))
    (dolist (mapping ecard-org-property-mappings)
      (let* ((org-prop (nth 0 mapping))
             (ecard-slot (nth 1 mapping))
             (params (nth 2 mapping))
             (existing (assq ecard-slot result)))
        (if existing
            (push (cons org-prop params) (cdr existing))
          (push (cons ecard-slot (list (cons org-prop params))) result))))
    result))

(defun ecard-org--unique-prop-name (base used-counts)
  "Return a unique Org property name based on BASE.
USED-COUNTS is a hash table mapping already-emitted base names to
the number of times they have appeared.  The first occurrence of
BASE returns BASE unchanged; subsequent occurrences become BASE_2,
BASE_3, ... so that no two `:KEY:' lines collide and
`org-entry-get' (which only returns the first match) does not lose
the trailing values.  USED-COUNTS is mutated as a side effect."
  (let* ((current (gethash base used-counts 0))
         (name (if (zerop current) base
                 (format "%s_%d" base (1+ current)))))
    (puthash base (1+ current) used-counts)
    name))

(defun ecard-org--escape-prop-value (s)
  "Escape S for safe placement on a single Org `:KEY: VALUE' line.
Embedded CR/LF break Org's `:PROPERTIES:'/`:END:' parser, so they are
folded to a single space.  No other transformation is performed; the
caller is responsible for whatever round-trippable encoding it wants."
  (if (stringp s)
      (replace-regexp-in-string "[\r\n]+" " " s)
    (format "%s" s)))

(defun ecard-org--sanitize-heading (s)
  "Sanitize S for safe insertion as the text of an Org heading.
Strips leading `*' characters and any embedded line breaks so the
resulting line cannot be confused with a sibling/child heading or with
the start of a properties drawer.  Returns the empty string when S is
nil or non-string."
  (cond
   ((or (null s) (not (stringp s))) "")
   (t
    (let ((flat (replace-regexp-in-string "[\r\n]+" " " s)))
      ;; Drop leading `*' (any number, plus separating whitespace) so a
      ;; pathological FN like "* Bob *" cannot reopen a heading.
      (replace-regexp-in-string "\\`\\*+[ \t]*" "" flat)))))

;;; Org to vCard Conversion

(defun ecard-org-entry-to-ecard ()
  "Convert current Org entry at point to ecard object.
Returns nil if entry is not a contact (no VCARD property or
contact-like properties).

The entry heading becomes the FN (formatted name) property.
Properties are mapped according to `ecard-org-property-mappings'.

Example:
  * John Doe
  :PROPERTIES:
  :VCARD: t
  :EMAIL: john@example.com
  :MOBILE: +1-555-1234
  :ORG: Example Corp;Engineering
  :END:

Returns a ecard object with FN, EMAIL, TEL, and ORG properties."
  (save-excursion
    (org-back-to-heading t)
    (when (ecard-org--is-contact-p)
      ;; H-ORG-8: stamp a stable ID on this heading before reading
      ;; properties so that the resulting vCard has a UID and round
      ;; trips back to the same Org node instead of duplicating.
      ;; `org-id-get-create' is a no-op when an ID already exists,
      ;; declines to operate in non-file buffers, and any unexpected
      ;; failure is silenced rather than abort the export.
      (when (and ecard-org-auto-generate-uid
                 buffer-file-name
                 (require 'org-id nil t))
        (ignore-errors (org-id-get-create)))
      (let* ((properties (org-entry-properties))
             (heading (org-get-heading t t t t))
             (vc (ecard-create :fn heading)))

        ;; Handle N (structured name) if present
        (when-let ((n-value (cdr (assoc "N" properties))))
          (ecard-set-property vc 'n
                              (ecard-org--pad-components
                               (split-string n-value ";") 5)))

        ;; Map all properties according to mappings.  A nil parsed
        ;; value signals that the input was rejected (e.g. free-text
        ;; :LOCATION: that cannot be coerced into a valid GEO URI);
        ;; skip such values so the resulting vCard never carries
        ;; malformed data.
        (dolist (mapping ecard-org-property-mappings)
          (let* ((org-prop (nth 0 mapping))
                 (ecard-slot (nth 1 mapping))
                 (params (nth 2 mapping))
                 (org-value (cdr (assoc org-prop properties))))
            (when org-value
              (let ((parsed-value (ecard-org--parse-org-value org-value ecard-slot)))
                (when parsed-value
                  (ecard-add-property vc ecard-slot parsed-value params))))))

        ;; H-ORG-11: optionally export unknown properties as
        ;; X-ORG-NAME on the resulting vCard.  The previous
        ;; implementation funnelled them through `ecard-add-property',
        ;; which signals `invalid-slot-name' for any X-* symbol since
        ;; cl-defstruct lacks those slots.  Write directly to the
        ;; `:extended' alist where these properties actually live.
        ;; Already-X-prefixed names are preserved as-is to avoid
        ;; X-ORG-X-FOO double wrapping.
        (when ecard-org-export-unknown-properties
          (let ((mapped-props (mapcar #'car ecard-org-property-mappings))
                (extended (ecard-extended vc)))
            (dolist (prop properties)
              (let ((prop-name (car prop))
                    (prop-value (cdr prop)))
                (unless (or (member prop-name mapped-props)
                            (member prop-name
                                    '("CATEGORY" "ITEM" "VCARD" "N" "ID")))
                  (let* ((x-name (if (string-prefix-p "X-" prop-name)
                                     prop-name
                                   (concat "X-ORG-" prop-name)))
                         (x-prop (ecard-property
                                  :name x-name :value prop-value))
                         (existing (assoc x-name extended)))
                    (if existing
                        (setcdr existing (append (cdr existing)
                                                 (list x-prop)))
                      (setq extended
                            (append extended
                                    (list (cons x-name (list x-prop))))))))))
            (setf (ecard-extended vc) extended)))

        vc))))

(defun ecard-org-buffer-to-vcards ()
  "Export all contacts in current buffer to list of ecard objects.
Only processes entries marked as contacts (see `ecard-org--is-contact-p').

The current buffer's narrowing is widened for the duration of the
scan so that all contacts are returned even when the user has called
`narrow-to-subtree' or similar.  Point and the prior restriction are
restored on return.

Returns a list of ecard objects, one per contact entry.
Returns nil if no contacts found.

Example:
  (let ((vcards (ecard-org-buffer-to-vcards)))
    (message \"Found %d contacts\" (length vcards)))"
  (let ((vcards '()))
    (save-excursion
      (save-restriction
        (widen)
        (org-map-entries
         (lambda ()
           (when-let ((vc (ecard-org-entry-to-ecard)))
             (push vc vcards)))
         nil nil)))
    (nreverse vcards)))

(defun ecard-org-region-to-vcards ()
  "Export contacts in active region to list of ecard objects.
Only processes entries within the region that are marked as contacts.

Signals an error if no region is active.
Returns a list of ecard objects, one per contact entry.
Returns nil if no contacts found in region."
  (unless (use-region-p)
    (user-error "No active region"))
  (let ((vcards '()))
    (org-map-entries
     (lambda ()
       (when-let ((vc (ecard-org-entry-to-ecard)))
         (push vc vcards)))
     nil 'region)
    (nreverse vcards)))

(defun ecard-org-subtree-to-vcards ()
  "Export contacts in current subtree to list of ecard objects.
Processes the current entry and all its children.

Returns a list of ecard objects, one per contact entry.
Returns nil if no contacts found in subtree."
  (let ((vcards '()))
    (org-map-entries
     (lambda ()
       (when-let ((vc (ecard-org-entry-to-ecard)))
         (push vc vcards)))
     nil 'tree)
    (nreverse vcards)))

;;; vCard to Org Conversion

(defun ecard-org-ecard-to-entry (vc &optional level)
  "Convert ecard object VC to Org entry string.
LEVEL specifies heading level (defaults to 1).

Returns a string containing a complete Org entry with properties.
The FN property becomes the heading.
All vCard properties are mapped to Org properties according to
`ecard-org-property-mappings'.

If `ecard-org-auto-mark-contacts' is non-nil, adds :VCARD: t property.

Example:
  (ecard-org-ecard-to-entry my-ecard 1)
  => \"* John Doe
  :PROPERTIES:
  :VCARD: t
  :EMAIL: john@example.com
  ...
  :END:
  \""
  (let* ((level (or level 1))
         (stars (make-string level ?*))
         (fn (or (ecard-get-property-value vc 'fn) "Unknown"))
         (properties '()))

    ;; Add VCARD marker if configured
    (when ecard-org-auto-mark-contacts
      (push (cons "VCARD" "t") properties))

    ;; Handle N (structured name) if present and different from FN
    (when-let ((n (ecard-get-property-value vc 'n)))
      (push (cons "N" (mapconcat (lambda (component)
                                   (if (stringp component) component
                                     (format "%s" component)))
                                 (ecard-org--pad-components n 5)
                                 ";"))
            properties))

    ;; Build reverse mapping for efficiency.  Track how many times we
    ;; have already emitted each Org property name so collisions
    ;; (e.g. multiple EMAIL;TYPE=work entries) become EMAIL_WORK,
    ;; EMAIL_WORK_2, ... instead of duplicating a key the Org parser
    ;; would silently dedupe to the first.
    (let ((reverse-mappings (ecard-org--get-reverse-mappings))
          (used-counts (make-hash-table :test 'equal)))

      ;; Process each vCard slot.  H-ORG-13: dropped the
      ;; `ignore-errors' wrapper that used to swallow legitimate
      ;; programming mistakes; the cl-defstruct-based accessor
      ;; returns nil for unknown slots and never raises.
      (dolist (slot-mappings reverse-mappings)
        (let* ((ecard-slot (car slot-mappings))
               (_org-mappings (cdr slot-mappings))
               (ecard-props (ecard--slot-value vc ecard-slot)))

          ;; Process each property value for this slot
          (dolist (prop ecard-props)
            (let* ((value (ecard-property-value prop))
                   (params (ecard-property-parameters prop))
                   (org-prop (ecard-org--find-org-prop-for-ecard-prop ecard-slot params)))

              (if org-prop
                  ;; Mapped property
                  (let* ((formatted-value (ecard-org--format-ecard-value value ecard-slot))
                         (final-prop (ecard-org--unique-prop-name org-prop used-counts)))
                    (push (cons final-prop formatted-value) properties))
                ;; Unmapped property
                (when ecard-org-import-unmapped-properties
                  (let* ((prop-name (upcase (symbol-name ecard-slot)))
                         (formatted-value (ecard-org--format-ecard-value value ecard-slot))
                         (final-prop (ecard-org--unique-prop-name prop-name used-counts)))
                    (push (cons final-prop formatted-value) properties))))))))

      ;; H-ORG-12: also iterate `:extended' so X-* properties present
      ;; on the imported vCard survive into Org.  Without this, the
      ;; only path from a vCard to Org dropped every X-NAME entirely.
      (when ecard-org-import-unmapped-properties
        (dolist (entry (ecard-extended vc))
          (let ((name (car entry))
                (props (cdr entry)))
            (dolist (prop props)
              (let* ((value (ecard-property-value prop))
                     (str-value (cond
                                 ((stringp value) value)
                                 ((listp value) (mapconcat
                                                 (lambda (v)
                                                   (if (stringp v) v (format "%s" v)))
                                                 value ","))
                                 (t (format "%s" value))))
                     (final-prop (ecard-org--unique-prop-name (upcase name)
                                                              used-counts)))
                (push (cons final-prop str-value) properties)))))))

    ;; Format as Org entry.  Sanitize the heading so wild FN values
    ;; (containing newlines or leading asterisks) cannot break the
    ;; surrounding outline structure, and escape every property value
    ;; so embedded CR/LF cannot escape the drawer onto a stray line.
    (let ((safe-fn (ecard-org--sanitize-heading fn)))
      (when (string-empty-p safe-fn)
        (setq safe-fn "Unknown"))
      (concat
       (format "%s %s\n" stars safe-fn)
       ":PROPERTIES:\n"
       (mapconcat (lambda (p)
                    (format ":%s: %s"
                            (car p)
                            (ecard-org--escape-prop-value (cdr p))))
                  (nreverse properties)
                  "\n")
       "\n:END:\n"))))

;;; Interactive Export Commands

;;;###autoload
(defun ecard-org-export-buffer (file)
  "Export all contacts in current buffer to FILE (.vcf).
Prompts for filename if called interactively.

Only exports entries marked as contacts (see `ecard-org--is-contact-p').
The file is created or overwritten with vCard 4.0 format data.

Returns the number of contacts exported, or nil if none found."
  (interactive "FExport contacts to vCard file: ")
  (let* ((vcards (ecard-org-buffer-to-vcards))
         (count (length vcards)))
    (if (zerop count)
        (progn
          (message "No contacts found to export")
          nil)
      (with-temp-file file
        (dolist (vc vcards)
          (insert (ecard-serialize vc))
          (insert "\n")))
      (message "Exported %d contact%s to %s"
               count (if (= count 1) "" "s") file)
      count)))

;;;###autoload
(defun ecard-org-export-region (file)
  "Export contacts in active region to FILE (.vcf).
Prompts for filename if called interactively.

Signals an error if no region is active.
Only exports entries within the region marked as contacts.

Returns the number of contacts exported, or nil if none found."
  (interactive "FExport region to vCard file: ")
  (unless (use-region-p)
    (user-error "No active region"))
  (let* ((vcards (ecard-org-region-to-vcards))
         (count (length vcards)))
    (if (zerop count)
        (progn
          (message "No contacts found in region")
          nil)
      (with-temp-file file
        (dolist (vc vcards)
          (insert (ecard-serialize vc))
          (insert "\n")))
      (message "Exported %d contact%s from region to %s"
               count (if (= count 1) "" "s") file)
      count)))

;;;###autoload
(defun ecard-org-export-subtree (file)
  "Export contacts in current subtree to FILE (.vcf).
Prompts for filename if called interactively.

Exports the current entry and all its children that are marked as contacts.

Returns the number of contacts exported, or nil if none found."
  (interactive "FExport subtree to vCard file: ")
  (let* ((vcards (ecard-org-subtree-to-vcards))
         (count (length vcards)))
    (if (zerop count)
        (progn
          (message "No contacts found in subtree")
          nil)
      (with-temp-file file
        (dolist (vc vcards)
          (insert (ecard-serialize vc))
          (insert "\n")))
      (message "Exported %d contact%s from subtree to %s"
               count (if (= count 1) "" "s") file)
      count)))

;;; Interactive Import Commands

(defun ecard-org--insert-vcards (vcards level)
  "Insert VCARDS at point as level-LEVEL Org entries.
Each vCard's converted entry is inserted at the current value of
point, separated by a single newline.  Point ends up immediately
after the last inserted entry."
  (unless (bolp) (insert "\n"))
  (dolist (vc vcards)
    (insert (ecard-org-ecard-to-entry vc level))
    (insert "\n")))

;;;###autoload
(defun ecard-org-import-file (file &optional level)
  "Import vCards from FILE into current buffer at point.
LEVEL specifies heading level for imported entries (default 1).
Plain `C-u' (without a numeric argument) is interpreted as level 1
so users do not have to type a number (H-ORG-17).  Prompts for
filename if called interactively.

Inserts Org entries for all vCards found in FILE *at point*, leaving
point immediately after the last inserted entry.  If point is not at
the beginning of a line, a newline is inserted first to keep the
heading on its own line.  The current buffer must be in `org-mode'.

If `ecard-org-auto-mark-contacts' is non-nil, imported entries
are marked with :VCARD: t property.

Returns the number of contacts imported, or nil if none found."
  (interactive "fImport vCard file: \nP")
  (unless (derived-mode-p 'org-mode)
    (user-error "Current buffer is not in `org-mode'"))
  (let* ((level (cond ((numberp level) level)
                      ((null level) 1)
                      (t (max 1 (prefix-numeric-value level)))))
         (vcards-raw (ecard-compat-parse-file file))
         ;; Compat may hand back a single ecard struct for single-card
         ;; files; normalize to a list so `length' and `dolist' do the
         ;; right thing (H-ORG-14).
         (vcards (if (or (null vcards-raw) (listp vcards-raw))
                     vcards-raw
                   (list vcards-raw)))
         (count (length vcards)))
    (if (zerop count)
        (progn
          (message "No vCards found in %s" file)
          nil)
      (ecard-org--insert-vcards vcards level)
      (message "Imported %d contact%s from %s"
               count (if (= count 1) "" "s") file)
      count)))

;;;###autoload
(defun ecard-org-import-buffer (&optional buffer level)
  "Import vCards from BUFFER into current buffer at point.
BUFFER defaults to the current buffer.
LEVEL specifies heading level for imported entries (default 1).

Parses vCard data from BUFFER and inserts Org entries *at point*
in the destination buffer.  If point is not at the beginning of a
line, a newline is inserted first to keep the heading on its own
line.  The destination buffer must be in `org-mode'.

Supports vCard 2.1, 3.0, and 4.0 formats via compatibility layer.
Returns the number of contacts imported, or nil if none found."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Current buffer is not in `org-mode'"))
  (let* ((buffer (or buffer (current-buffer)))
         (level (or level 1))
         (vcards-raw (with-current-buffer buffer
                       (ecard-compat-parse-buffer)))
         ;; Ensure vcards is always a list
         (vcards (if (or (null vcards-raw) (listp vcards-raw))
                     vcards-raw
                   (list vcards-raw)))
         (count (length vcards)))
    (if (zerop count)
        (progn
          (message "No vCards found in buffer")
          nil)
      (ecard-org--insert-vcards vcards level)
      (message "Imported %d contact%s from buffer"
               count (if (= count 1) "" "s"))
      count)))

;;;###autoload
(defun ecard-org-import-region (start end &optional level)
  "Import vCards from region between START and END.
LEVEL specifies heading level for imported entries (default 1).
Plain `C-u' is interpreted as level 1 (H-ORG-17).

Parses vCard data from the region and inserts Org entries *at the
post-region point*, leaving point immediately after the last inserted
entry.  The destination buffer must be in `org-mode'.

Supports vCard 2.1, 3.0, and 4.0 formats via compatibility layer.
Returns the number of contacts imported, or nil if none found."
  (interactive "r\nP")
  (unless (derived-mode-p 'org-mode)
    (user-error "Current buffer is not in `org-mode'"))
  (let* ((level (cond ((numberp level) level)
                      ((null level) 1)
                      (t (max 1 (prefix-numeric-value level)))))
         (ecard-text (buffer-substring-no-properties start end))
         (vcards-raw (with-temp-buffer
                       (insert ecard-text)
                       (goto-char (point-min))
                       (ecard-compat-parse-buffer)))
         ;; Ensure vcards is always a list
         (vcards (if (or (null vcards-raw) (listp vcards-raw))
                     vcards-raw
                   (list vcards-raw)))
         (count (length vcards)))
    (if (zerop count)
        (progn
          (message "No vCards found in region")
          nil)
      ;; Move past the region the user selected before inserting, so we
      ;; do not write into the middle of the source data the caller
      ;; just highlighted.
      (goto-char end)
      (ecard-org--insert-vcards vcards level)
      (message "Imported %d contact%s from region"
               count (if (= count 1) "" "s"))
      count)))

;;; Utility Functions

(defun ecard-org-validate-entry ()
  "Validate current Org entry as a vCard contact.
Checks that required properties are present and well-formed.
Returns t if valid, nil otherwise.
Displays warnings for any issues found."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (let ((issues '())
          (fn (org-get-heading t t t t)))

      ;; Check if marked as contact
      (unless (ecard-org--is-contact-p)
        (push "Entry not marked as contact (no VCARD property)" issues))

      ;; FN is required
      (when (or (null fn) (string-empty-p fn))
        (push "Missing or empty heading (FN required)" issues))

      ;; Check structured properties format
      (when-let ((org-val (org-entry-get nil "ORG")))
        (unless (string-match-p ";" org-val)
          (push "ORG property should contain semicolon-separated components" issues)))

      (when-let ((adr-home (org-entry-get nil "ADDRESS_HOME")))
        (unless (string-match-p ";" adr-home)
          (push "ADDRESS_HOME should contain semicolon-separated components" issues)))

      (when-let ((adr-work (org-entry-get nil "ADDRESS_WORK")))
        (unless (string-match-p ";" adr-work)
          (push "ADDRESS_WORK should contain semicolon-separated components" issues)))

      ;; Report issues
      (if issues
          (progn
            (message "Validation issues:\n%s"
                     (mapconcat #'identity issues "\n"))
            nil)
        (message "Entry is valid")
        t))))

(defun ecard-org-count-contacts ()
  "Count number of contacts in current buffer.
The buffer is widened for the count so a narrowed view does not
under-report.  Returns the count and displays it in the message area."
  (interactive)
  (let ((count 0))
    (save-excursion
      (save-restriction
        (widen)
        (org-map-entries
         (lambda ()
           (when (ecard-org--is-contact-p)
             (setq count (1+ count))))
         nil nil)))
    (message "Found %d contact%s" count (if (= count 1) "" "s"))
    count))

(provide 'ecard-org)
;;; ecard-org.el ends here
