# ecard Package — Comprehensive Review Findings

**Date:** 2026-04-28
**Reviewers:** 9 specialized agents (elisp-reviewer ×7, security-reviewer, perf-reviewer), all Opus 4.7
**Scope:** All 25 `*.el` files in `/Users/johnw/src/dot-emacs/lisp/ecard/` (~19,668 LOC)
**Specifications consulted:**
- RFC 6350 (vCard 4.0) — `RFC/rfc6350.txt`
- RFC 2425 (MIME directory profile) — `RFC/rfc2425.txt`
- RFC 2426 (vCard 3.0) — `RFC/rfc2426.txt`
- vCard 2.1 — `RFC/vcard-21.txt`
- RFC 6352 (CardDAV) — `RFC/rfc6352.txt`
- RFC 4918 (WebDAV), RFC 6578 (sync collection), RFC 6764 (CalDAV/CardDAV discovery) consulted as needed

**Methodology:** 7 module-specific elisp-reviewer passes plus cross-cutting security and performance audits. Four reviews (CardDAV, sync, org, UI) ran twice — once with implicit model and once with explicit `model: "opus"` — and the union of both passes is reported. The two passes converged on every CRITICAL finding; the consolidated list is the canonical set.

---

## Severity Summary

| Severity | Count |
|----------|------:|
| 🔴 CRITICAL | 17 |
| 🟠 HIGH | 38 |
| 🟡 MEDIUM | 32 |
| 🔵 LOW | 18 |
| **Total** | **105** |

---

## Quick Index

- [CRITICAL Findings](#critical-findings)
- [HIGH Findings — Core (`ecard.el`)](#high-findings--core-ecardel)
- [HIGH Findings — Compatibility (`ecard-compat.el`)](#high-findings--compatibility-ecard-compatel)
- [HIGH Findings — CardDAV](#high-findings--carddav)
- [HIGH Findings — Sync](#high-findings--sync)
- [HIGH Findings — Org Integration](#high-findings--org-integration)
- [HIGH Findings — UI / Display / Widget](#high-findings--ui--display--widget)
- [HIGH Findings — Tools / Adapter](#high-findings--tools--adapter)
- [HIGH Findings — Security](#high-findings--security)
- [HIGH Findings — Performance](#high-findings--performance)
- [MEDIUM Findings](#medium-findings)
- [LOW Findings](#low-findings)
- [Cross-Cutting Recommendations](#cross-cutting-recommendations)

---

## CRITICAL Findings

These will cause data loss, credential leaks, or RFC non-conformance in real-world use. Fix first.

### C1. Line unfolding violates RFC 6350 §3.2

- **File**: `ecard.el#L300-L325`
- **RFC**: §3.2 — "CRLF immediately followed by a single white space character"
- **Category**: Spec violation / Bug
- **Confidence**: 98
- **Problem**: `split-string text "[\r\n]+" t` collapses any run of CR/LF into a single split, so original CRLF boundaries are lost. The unfolder fires on any line beginning with WSP, even when there was a blank line between them. RFC §3.2 specifies unfolding only when CRLF is *immediately* followed by a single WSP.
- **Impact**:
  - Two physical CRLFs followed by a leading space mis-glue an unrelated property onto the previous one.
  - Bare `\r` or `\n` are accepted as delimiters (over-permissive).
  - A line containing just a single space becomes nothing and is dropped.
- **Fix**:
  ```elisp
  (defun ecard--unfold-lines (text)
    (let ((unfolded (replace-regexp-in-string
                     "\r\n[ \t]\\|\n[ \t]\\|\r[ \t]" "" text)))
      (split-string unfolded "\r\n\\|\n\\|\r" t)))
  ```

### C2. Serializer escapes URI/date/integer values — produces invalid output

- **File**: `ecard.el#L695-L709`, `#L414-L422`
- **RFC**: §3.4 "In all other cases, escaping MUST NOT be used"
- **Category**: Spec violation / Bug
- **Confidence**: 99
- **Problem**: `ecard--format-property` blindly calls `ecard--escape-value` for every non-list scalar. For `URL:https://example.com/path,extra` the serializer emits `URL:https://example.com/path\,extra`, which is non-conforming per RFC 3986/RFC 6350.
- **Impact**: Generated vCards fail to round-trip through RFC 6350-conformant readers (Apple Contacts, libvobject, strict CardDAV servers).
- **Fix**: Add a value-type table keyed by property name (TEXT, URI, DATE-AND-OR-TIME, …) and dispatch escape vs raw emission. Honor `VALUE=` parameter when present.

### C3. Serializer escapes semicolons in TEXT-typed properties

- **File**: `ecard.el#L414-L422`
- **RFC**: §3.4 / §4 ABNF: `text = *TEXT-CHAR; TEXT-CHAR = "\\" / "\," / "\n" / WSP / NON-ASCII / %x21-2B / %x2D-5B / %x5D-7E`
- **Category**: Spec violation / Bug
- **Confidence**: 95
- **Problem**: For non-structured properties (FN, NOTE, EMAIL) the value type is plain `text`. The `text` ABNF does NOT include `\;`. The serializer always escapes `;`, producing non-conforming output.
- **Impact**: Strict parsers reject the output. Roundtrips through other tools mangle.
- **Fix**: Track value type per property. For TEXT, escape only `\\`, `\,`, `\n`. For compound (N/ADR/ORG/CLIENTPIDMAP/GENDER) escape `\;` only inside components.

### C4. QUOTED-PRINTABLE soft-line-break stripping is destructive

- **File**: `ecard-compat.el#L120`
- **RFC**: vCard 2.1 §2.1.3, RFC 1521
- **Category**: Bug / Spec violation
- **Confidence**: 95
- **Problem**: `(replace-regexp-in-string "=[\r\n]+" "" encoded-value)` removes `=` followed by line-end characters globally on the *raw line*, but callers already pass each line through RFC 822 LWSP-unfolding. After RFC 822 unfold, `=\r\n ` continuation markers are gone and bytes are spliced incorrectly.
- **Impact**: Multi-line addresses, NOTE/LABEL with `=0D=0A` lose data or splice across separators. Outlook/Palm 2.1 exports universally corrupt.
- **Fix**: vCard 2.1 QP requires a separate unfold *before* generic line-unfolding. Detect `ENCODING=QUOTED-PRINTABLE` on a property header; collect physical lines until one does not end with `=`; concatenate with trailing `=` removed; *then* decode.

### C5. Charset coding-system mapping uses bare `intern`

- **File**: `ecard-compat.el#L166`
- **RFC**: vCard 2.1 §2.1.6
- **Category**: Bug / Spec violation
- **Confidence**: 99
- **Problem**: `(intern (downcase charset))` only coincidentally works for `ISO-8859-1`. `Windows-1252` becomes `windows-1252` (not a valid Emacs coding-system; should be `cp1252`). `Shift_JIS` should be `japanese-shift-jis`. `GB2312` should be `chinese-gb2312`.
- **Impact**: Real-world legacy vCards from Windows applications produce mojibake or raw-byte strings that later UTF-8-fail.
- **Fix**:
  ```elisp
  (defconst ecard-compat--charset-alist
    '(("ISO-8859-1" . iso-8859-1) ("ISO-8859-15" . iso-8859-15)
      ("WINDOWS-1252" . cp1252) ("WINDOWS-1251" . cp1251)
      ("UTF-8" . utf-8) ("US-ASCII" . us-ascii)
      ("SHIFT_JIS" . japanese-shift-jis) ("EUC-JP" . japanese-iso-8bit)
      ("GB2312" . chinese-gb2312) ("BIG5" . big5)
      ("KOI8-R" . koi8-r)))
  ```
  Look up case-insensitively; fall back to `coding-system-from-name`; warn if unknown.

### C6. QP decoder treats string indices as character indices, not bytes

- **File**: `ecard-compat.el#L124-L138`
- **RFC**: vCard 2.1 §2.1.3
- **Category**: Bug
- **Confidence**: 92
- **Problem**: `aref encoded-value i` reads an Emacs *character*, not a byte. For `=82=A0` in Shift_JIS, each byte is treated as an independent codepoint instead of a multi-byte sequence.
- **Impact**: Charset conversion silently broken for any non-Latin-1 charset.
- **Fix**: Build a *unibyte string* of decoded bytes, then pass it through `decode-coding-string`:
  ```elisp
  (let ((unibyte (apply #'unibyte-string (nreverse byte-list))))
    (decode-coding-string unibyte
      (if charset (ecard-compat--lookup-coding charset) 'utf-8)))
  ```
  Clamp byte to 0-255 to defend against malformed `=XX`.

### C7. `ecard-tools-serialize` always downgrades 4.0 → 3.0

- **File**: `ecard-tools-adapter.el#L687-L691`
- **Category**: Round-trip fidelity
- **Confidence**: 95
- **Problem**: `ecard-tools-serialize` unconditionally converts `VERSION:4.0` back to `VERSION:3.0` regardless of source. Combined with `ecard-tools--convert-vcard-3-to-4` in `ecard-tools-parse-file`, every read/write cycle silently downgrades. `ecard.el` rejects `VERSION:3.0`.
- **Impact**: Files written by tools layer cannot be re-parsed by it. External 4.0 consumers receive mislabeled 3.0.
- **Fix**:
  ```elisp
  (defun ecard-tools-serialize (vc)
    (let ((source-version (ecard-tools--get-extended-property vc 'source-version))
          (v4-text (ecard-serialize vc)))
      (if (equal source-version "3.0")
          (ecard-tools--convert-vcard-4-to-3 v4-text)
        v4-text)))
  ```

### C8. `ecard-tools--set-extended-property` no-ops on critical metadata

- **File**: `ecard-tools-adapter.el#L596-L616`
- **Category**: Bug / API design
- **Confidence**: 95
- **Problem**: The setter explicitly *refuses* to store properties named `file-path`, `valid-p`, `modified-p`, `raw` — the exact metadata used throughout the codebase. Reads via `ecard-tools--get-extended-property` go to `(ecard-extended vc)` which only returns vCard X-* properties.
- **Impact**: `(ecard-tools-vcard-file-path vc)` is permanently `nil`. Every directory-level command (`ecard-tools-cleanup-directory`, `-sort-by-completeness`, `-add-uids`, `-auto-repair-directory`) silently does nothing.
- **Fix**: Use a separate slot or weak hash table for internal metadata, distinct from the `:extended` slot for X-* properties:
  ```elisp
  (defvar ecard-tools--metadata
    (make-hash-table :test 'eq :weakness 'key))
  (defun ecard-tools--get-extended-property (vc key)
    (gethash (cons vc key) ecard-tools--metadata))
  (defun ecard-tools--set-extended-property (vc key val)
    (puthash (cons vc key) val ecard-tools--metadata))
  ```

### C9. PUT lacks `If-None-Match: *` for resource creation

- **File**: `ecard-carddav.el#L825-L886`
- **RFC**: RFC 6352 §6.3.2 (lines 822-834)
- **Category**: Spec violation / Bug
- **Confidence**: 100
- **Problem**: For create operations (no etag), `ecard-carddav-put-ecard` issues a bare PUT with no `If-None-Match: *` guard. RFC explicitly directs clients to use this header on creating PUTs to avoid silently overwriting an existing resource.
- **Impact**: Two clients picking the same UID-derived path can silently clobber each other's contact.
- **Fix**: Add `:create` flag (or treat `etag = nil` as create) and emit `("If-None-Match" . "*")`. Handle 412 as "resource already exists, refusing to overwrite".

### C10. `ecard-sync-entry` never sends `If-Match` on update

- **File**: `ecard-sync.el#L676-L682`
- **Category**: Data loss / Concurrency
- **Confidence**: 95
- **Problem**: Even though `server-resource` carries `:etag`, the call passes `nil`. The server performs an unconditional overwrite.
- **Impact**: Concurrent edits silently lost. CardDAV's primary safety mechanism is bypassed.
- **Fix**:
  ```elisp
  (let ((etag (and server-resource (oref server-resource etag))))
    (ecard-carddav-put-ecard addressbook path final-vc etag le))
  ```
  On `ecard-carddav-conflict-error` (412), re-fetch and retry merge.

### C11. Stale resource cache reused across sync iterations

- **File**: `ecard-sync.el#L153-L155, L472-L496, L697-L715`
- **Category**: Data loss / Idempotency
- **Confidence**: 92
- **Problem**: `ecard-sync--resource-cache` is populated once and never invalidated. After PUT N, entry N+1 still sees the pre-upload snapshot.
- **Impact**: Long sync runs lose data; running sync twice is *not* idempotent.
- **Fix**: After each successful PUT, replace the matching entry in `ecard-sync--resource-cache` with the resource returned by `ecard-carddav-put-ecard` (carries fresh ETag). On 412/409, refetch and retry once.

### C12. UID lookup uses `string-suffix-p` on path

- **File**: `ecard-sync.el#L488-L496`
- **RFC**: RFC 6350 §6.7.6, RFC 6352 §3
- **Category**: Bug / Data loss
- **Confidence**: 95
- **Problem**: `ecard-sync--find-resource-by-uid` matches with `string-suffix-p` on `(concat uid ".vcf")`. CardDAV servers (Radicale, SOGo, Google) often generate filenames from internal IDs that don't contain the UID at all.
- **Impact**: Wrong vCard merged into local entry — silent data corruption.
- **Fix**:
  ```elisp
  (cl-find-if (lambda (entry)
                (let ((vc-uid (ecard-get-property-value (cdr entry) 'uid)))
                  (and vc-uid (string= vc-uid uid))))
              entries)
  ```

### C13. `ecard-sync-all-entries` infinite loop after buffer mutation

- **File**: `ecard-sync.el#L703-L715`
- **Category**: Bug / Data loss
- **Confidence**: 88
- **Problem**: The outer loop uses `re-search-forward org-heading-regexp`. `org-set-property`, `org-set-tags`, body-replacement (L450-L454) reposition point and rewrite the heading line, making the search re-find the same heading. Errors are caught silently with no progress check.
- **Impact**: Tight loop hammering the server; multiplied side effects per iteration.
- **Fix**: Use `org-map-entries` with a forward-progress assertion `(unless (> (point) prev) (forward-line 1))`. Bail out after K consecutive errors.

### C14. Plaintext passwords persisted to user's `custom-file`

- **File**: `ecard-display.el#L168-L196`, `ecard-carddav.el#L106-L150`
- **Category**: Auth / Credential storage
- **Confidence**: 99
- **Problem**: `ecard-display-servers-add` reads a `:password` via `read-passwd`, then calls `customize-save-variable` which serializes the entire plist (including plaintext password) into the user's `custom-file`. Often committed to dotfile repos.
- **Impact**: Permanent on-disk credential leak — backups, Time Machine, public dotfile repos.
- **Fix**:
  - Remove `:password` plist key.
  - Use `auth-source-search :create t` for `~/.authinfo.gpg` storage.
  - Strip historical `:password` entries before `customize-save-variable`.
  - Document `auth-source` as canonical mechanism.

### C15. Save flow drops all non-widgeted properties

- **File**: `ecard-widget.el#L551-L624`
- **Category**: Bug / Data loss
- **Confidence**: 95
- **Problem**: `ecard-widget-get-value` starts from a re-parsed copy then unconditionally overwrites `email`, `tel`, `adr`, `url` slots. Properties not represented in the widget UI (BDAY, ANNIVERSARY, NICKNAME, GEO, KEY, IMPP, LANG, CATEGORIES, TZ, PHOTO, RELATED, X-*) survive only because untouched, but `ORG/TITLE/ROLE/NOTE` are set to `nil` when their widgets are empty.
- **Impact**: Saving a contact silently drops or zeroes properties whenever the widget represents a subset of the actual vCard. Round-trip data loss on every CardDAV PUT.
- **Fix**: For optional single-value fields, only clear the slot if it was previously populated and the user explicitly emptied it (track original state). Better: preserve all slots not touched by widgets — only mutate slots whose widgets were rendered.

### C16. No HTTPS scheme enforcement; auth header sent over plaintext HTTP

- **File**: `ecard-carddav.el#L461-L492, L530-L571, L825-L886`
- **Category**: TLS / MITM
- **Confidence**: 95
- **Problem**: `ecard-carddav--request` blindly issues requests to whatever `url` was passed. A user configuring `http://...` (typo or "internal" server) sends `Authorization: Basic <base64>` in cleartext. A server can return absolute hrefs with `http://` scheme, downgrading subsequent calls.
- **Impact**: Network-passive observer recovers the password on first request.
- **Fix**: Reject non-`https` schemes at request entry unless explicit `ecard-carddav-allow-insecure` opt-in is set. Refuse downgrade in `ecard-carddav--extract-principal-url` and `ecard-carddav--resolve-url`.

### C17. No TLS certificate verification check

- **File**: `ecard-carddav.el#L461-L492`
- **Category**: TLS / MITM
- **Confidence**: 90
- **Problem**: Package never asserts `gnutls-verify-error` is non-nil. On many older Emacs builds (older macOS, historic Debian), the default is `nil`, meaning TLS errors are warnings and a self-signed/MITM cert succeeds silently.
- **Impact**: MITM steals the password.
- **Fix**: Bind around requests:
  ```elisp
  (let ((gnutls-verify-error t)
        (network-security-level 'high))
    ...)
  ```
  Or assert at load time and refuse to run with credentials if not set.

---

## HIGH Findings — Core (`ecard.el`)

### H-CORE-1. Backslash-`\X` unescape silently drops backslash for unknown sequences

- **File**: `ecard.el#L336-L348`
- **RFC**: §3.4
- **Confidence**: 90
- **Problem**: For `\X` where `X ∉ {n,N,\,,;}`, code returns just `X`. A malformed input `C:\Users\foo` becomes `C:Usersfoo` — silent data loss.
- **Fix**: Preserve backslash literally for unknown escapes:
  ```elisp
  (_ (concat "\\" (string next)))
  ```

### H-CORE-2. Two inconsistent unescape implementations

- **File**: `ecard.el#L327-L349` vs `#L380-L412`
- **Confidence**: 85
- **Problem**: `ecard--unescape-value` strips backslash for unknown `\X`; `ecard--split-on-unescaped-semicolon` accumulates `"\\" + char` then re-runs unescape. Consistent only by accident.
- **Fix**: Consolidate to one canonical state-machine that walks the string once.

### H-CORE-3. `ecard--split-text-list` drops trailing empty component

- **File**: `ecard.el#L351-L378`
- **RFC**: §6.7.1, §6.2.3, §3.4
- **Confidence**: 92
- **Problem**: Final-component append guarded by `(when (> (length current) 0) ...)`. `CATEGORIES:foo,` and `CATEGORIES:foo,,bar` lose empty components. `--split-on-unescaped-semicolon` always pushes the final component — different behavior for two structured forms.
- **Fix**: Always push final component (drop the guard).

### H-CORE-4. `ecard--find-value-separator` uses heuristic guesswork

- **File**: `ecard.el#L493-L571`
- **RFC**: §3.3 grammar is unambiguous
- **Confidence**: 95
- **Problem**: RFC's grammar: separator is the first unquoted colon after the property name. `param-value` ABNF excludes `:`. The "gap-analysis" heuristic and URI-scheme sniffing on lines 530–569 misroute correct input — `tel:`, `urn:`, custom schemes all break.
- **Fix**: Take the first unquoted colon after the name. Period.

### H-CORE-5. Group regex allows `_`

- **File**: `ecard.el#L573-L602`
- **RFC**: §3.3 — `group = 1*(ALPHA / DIGIT / "-")`
- **Confidence**: 75
- **Fix**: Change `[a-zA-Z0-9_-]+` to `[a-zA-Z0-9-]+`.

### H-CORE-6. BEGIN/END/VERSION matching is case-sensitive

- **File**: `ecard.el#L823, L831`
- **RFC**: §3.3 — property names are case-insensitive
- **Confidence**: 80
- **Problem**: `(string-match-p "^BEGIN:VCARD" line)` is case-sensitive. Per §3.3, `begin:vcard` and `Begin:VCARD` are valid delimiters.
- **Fix**: Set `case-fold-search` to `t` in a `let`, or normalize via `(upcase ...)`.

### H-CORE-7. BEGIN/END regex has no end-anchor

- **File**: `ecard.el#L823`
- **Confidence**: 70
- **Problem**: `^BEGIN:VCARD` matches `BEGIN:VCARDxxx`.
- **Fix**: Use `"^BEGIN:VCARD\\s-*$"` and `"^END:VCARD\\s-*$"`.

### H-CORE-8. `ecard--create-internal` constructor signature mismatch

- **File**: `ecard.el#L88-L91, L171-L188`
- **Confidence**: 85
- **Problem**: `(:constructor ecard--create-internal)` produces a *positional* constructor, but `ecard-create` calls `(apply #'ecard--create-internal '(:fn (...) :email (...)))` — passing `:fn` as the value of slot `version`.
- **Fix**: `(:constructor ecard--create-internal (&key version source kind ... extended))`.

---

## HIGH Findings — Compatibility (`ecard-compat.el`)

### H-COMPAT-1. Missing CRLF/LF tolerance on BEGIN/END detection

- **File**: `ecard-compat.el#L90, L506, L509, L575-L577`
- **RFC**: vCard 2.1 §2.1.3
- **Confidence**: 80
- **Problem**: `^BEGIN:VCARD` not anchored at end. Matches `BEGIN:VCARDsomething`. Real 2.1 lines may include trailing whitespace from BlackBerry exports.
- **Fix**: Anchor as `"^BEGIN:VCARD[ \t\r]*\\'"`. Strip trailing whitespace per line after splitting.

### H-COMPAT-2. Property-line regex blocks valid 2.1 group syntax

- **File**: `ecard-compat.el#L317`
- **Confidence**: 75
- **Problem**: Rejects lines containing `[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]` *anywhere*. Lines with `\v` (0x0B) silently dropped.
- **Fix**: Restrict binary-data check to known binary properties only.

### H-COMPAT-3. PHOTO/LOGO MIME-type defaults wrong

- **File**: `ecard-compat.el#L150, L336-L354`
- **RFC**: RFC 2426 §2.6
- **Confidence**: 90
- **Problem**: `TYPE=GIF` becomes `image/jpeg` (the default).
- **Fix**:
  ```elisp
  (defconst ecard-compat--image-type-alist
    '(("JPEG" . "image/jpeg") ("JPG" . "image/jpeg")
      ("GIF" . "image/gif") ("PNG" . "image/png")
      ("BMP" . "image/bmp") ("TIFF" . "image/tiff")
      ("PS" . "application/postscript") ("PDF" . "application/pdf")))
  ```

### H-COMPAT-4. CHARSET=UTF-8 emitted in vCard 3.0 output

- **File**: `ecard-compat.el#L645-L650, L713-L717`
- **RFC**: RFC 2426 §5 forbids CHARSET in 3.0
- **Confidence**: 95
- **Problem**: vCard 3.0 eliminated the CHARSET parameter. Adding `CHARSET=UTF-8` violates RFC 2426. Strict 3.0 parsers (Address Book, Outlook 2003) reject the card.
- **Fix**: Remove CHARSET=UTF-8 emission for 3.0. Rename misleading `needs-quoted-printable-p` predicate.

### H-COMPAT-5. LABEL property silently dropped

- **File**: `ecard-compat.el#L57-L65`
- **RFC**: RFC 6350 §6.3.1, RFC 2426 §3.2.2
- **Confidence**: 90
- **Problem**: vCard 4.0 migrated LABEL data to a `LABEL=` parameter of the corresponding ADR; the conversion drops it instead.
- **Fix**: When encountering LABEL during 2.1/3.0 → 4.0, attach as `LABEL` parameter on a matched ADR with the same TYPE values; if no match, preserve as `X-LABEL`.

### H-COMPAT-6. AGENT property silently dropped

- **File**: `ecard-compat.el#L57`
- **RFC**: vCard 2.1 §2.4.4 / RFC 2426 §3.5.4
- **Confidence**: 90
- **Problem**: AGENT can hold a URI, an embedded escaped vCard, or a `VALUE=vcard` inline content. Dropping loses the entire delegated/assistant contact.
- **Fix**: Convert AGENT → `RELATED;TYPE=agent`. For URI form, use directly. For inline vCard, recursively parse, generate `urn:uuid:`, reference. At minimum preserve as `X-AGENT`.

### H-COMPAT-7. Cardinality replacement loses parameters of earlier value

- **File**: `ecard-compat.el#L378-L387`
- **Confidence**: 85
- **Problem**: Dual `when`/`unless` structure. Three+ occurrences of a singleton property end up with two stored, violating cardinality invariant.
- **Fix**:
  ```elisp
  (if (and (ecard--is-cardinality-one-property-p name) existing)
      (ecard--set-slot-value vc slot (list prop))
    (ecard--set-slot-value vc slot (cons prop existing)))
  ```

### H-COMPAT-8. `split-string ... ";" t "[ \t]*"` corrupts empty 2.1 components

- **File**: `ecard-compat.el#L291, L442`
- **Confidence**: 95
- **Problem**: Some legacy formats emit `TEL;;VOICE:` losing middle parameters.
- **Fix**: Allow empties in param parsing; filter only completely-empty resulting tokens.

### H-COMPAT-9. X-* extended properties silently dropped

- **File**: `ecard-compat.el#L368-L370`
- **Confidence**: 85
- **Problem**: `(intern "x-foo-bar")` is not in slot list, `ecard--slot-exists-p` returns nil, property silently dropped instead of going to `:extended`.
- **Impact**: All X-* properties lost in legacy → 4.0. Outlook-generated vCards (X-MS-OL-DEFAULT-POSTAL-ADDRESS, X-EVOLUTION-FILE-AS, etc.) lose most metadata.
- **Fix**: When `ecard--slot-exists-p` returns nil, check for `X-`/`x-` prefix and route to `(ecard-extended vc)` alist.

---

## HIGH Findings — CardDAV

### H-CARDDAV-1. `addressbook-multiget` sent with `Depth: 1`

- **File**: `ecard-carddav.el#L1012-L1016`, `ecard-carddav-sync.el#L437-L442`
- **RFC**: RFC 6352 §8.7 — "The request MUST include a Depth: 0 header"
- **Confidence**: 100
- **Fix**: Change both call sites to `'(("Depth" . "0"))`.

### H-CARDDAV-2. `sync-collection` REPORT sent with wrong `Depth`

- **File**: `ecard-carddav-sync.el#L343-L356`
- **RFC**: RFC 6578 §3.6
- **Confidence**: 85
- **Problem**: RFC 6578 prescribes `Depth: 0` for sync-collection requests; the depth comes from `<sync-level>` element, not HTTP header. Strict servers (Apple, SabreDAV) reject mismatched depth.
- **Fix**: Send `Depth: 0`. Keep `<sync-level>1</sync-level>` in body.

### H-CARDDAV-3. `ecard-carddav-discover-principal` PROPFINDs `.well-known/carddav` directly

- **File**: `ecard-carddav.el#L530-L571`
- **RFC**: RFC 6764 §6.5
- **Confidence**: 90
- **Problem**: `.well-known/carddav` should return 301/302 redirect; client should follow and PROPFIND the redirected location for `current-user-principal`.
- **Impact**: Servers conformant to RFC 6764 (Google, Apple, FastMail) fail without manual configuration.
- **Fix**: First HTTP request to `<host>/.well-known/carddav`; follow Location header. Then PROPFIND resolved URL. Allow user to skip discovery and pass `principal-url` directly.

### H-CARDDAV-4. Auth function called multiple times — credential prompts repeat

- **File**: `ecard-carddav.el#L340-L347`, `ecard-carddav-sync.el#L325, L436`
- **Confidence**: 90
- **Problem**: `ecard-carddav--get-auth` resolves the auth function fresh on every request. For `read-passwd` callbacks, user is prompted every HTTP call. In sync.el, `(oref server auth)` is used directly, so function-typed `:auth` crashes in `ecard-carddav-auth-get-header`.
- **Fix**: Cache resolved auth on the server with a TTL. Replace raw `(oref server auth)` calls with `(ecard-carddav--get-auth server)` consistently.

### H-CARDDAV-5. OAuth2 refresh raises "not implemented"

- **File**: `ecard-carddav-auth.el#L260-L265`
- **RFC**: RFC 6749 §6
- **Confidence**: 100
- **Problem**: `ecard-carddav-auth-refresh` for OAuth2 unconditionally signals `ecard-carddav-auth-error`. Long-running sessions cannot refresh. `ensure-valid` is only called in `server-create`.
- **Fix**: Implement refresh-token POST to `token-url` with `grant_type=refresh_token`. Or remove the OAuth2 class entirely until functional.

### H-CARDDAV-6. Authorization header may leak via `url-debug` / error logging

- **File**: `ecard-carddav.el#L473-L491`
- **Confidence**: 70
- **Problem**: `url-show-status` is suppressed but `url.el` puts headers in the request buffer. With `url-debug = t` or `M-x toggle-debug-on-error`, Basic credentials end up in `*Messages*` and `*URL-DEBUG*`.
- **Fix**: Document `url-debug` MUST NOT be enabled. Optionally `add-function :around url-http-create-request` to scrub Authorization. Switch to `auth-source` callbacks producing the secret only at header construction.

### H-CARDDAV-7. Auth header re-sent on cross-origin redirects

- **File**: `ecard-carddav.el#L461-L492`
- **Confidence**: 85
- **Problem**: `url-retrieve-synchronously` follows 3xx automatically; `url.el` doesn't strip auth on cross-origin redirects. A malicious server can return `302 Location: http://attacker.example/`.
- **Impact**: Single PROPFIND can exfiltrate credentials.
- **Fix**: Disable auto-redirect or wrap to verify final URL's host matches the original. Strip `Authorization` if host changes.

### H-CARDDAV-8. Cache index loaded via `read` — code-execution vector

- **File**: `ecard-carddav-sync.el#L185-L203`
- **Confidence**: 80
- **Problem**: `(read (buffer-string))` on `.index`. Contents are derived from CardDAV server responses; if cache dir is shared, malicious actor can plant `.index` with reader macros (`#.`) or large constructs causing DoS. Cross-version `cl-defstruct` schema upgrades silently corrupt.
- **Fix**: Use `read-from-string` and validate parsed expression strictly. Bind `read-circle` to `nil`. Add a version number to the index file format. Don't store parsed `ecard` in the index — store `path → (etag mtime serialized-vcard-text)` and re-parse on demand.

### H-CARDDAV-9. `with-timeout` buffer leak

- **File**: `ecard-carddav.el#L470-L492`
- **Confidence**: 85
- **Problem**: `with-timeout` signals an error; `url-retrieve-synchronously` may have created a buffer that's never killed. No `unwind-protect`. Slow servers cause buffer accumulation.
- **Fix**: Track returned buffer; in `unwind-protect` cleanup, kill any ` *http ` buffer. Or drop `with-timeout` and rely on `url-retrieve-synchronously`'s `timeout` argument.

### H-CARDDAV-10. PUT serializer ignores 3.0 path / always emits 4.0 line endings

- **File**: `ecard-carddav.el#L854-L865`
- **RFC**: RFC 6350 §3.2
- **Confidence**: 80
- **Problem**: For 3.0 servers, line-endings conversion only triggers when `line-endings = 'lf`. Content-Type is `text/vcard; charset=utf-8` even for legacy servers expecting `text/x-vcard`.
- **Fix**: Always normalize to CRLF before line-ending fixup. Use `Content-Type: text/vcard; charset=utf-8; version=3.0` (or 4.0).

### H-CARDDAV-11. Mock prefix-only `dom-by-tag` (namespace-naive)

- **File**: `ecard-carddav-mock.el#L460-L476`
- **Confidence**: 90
- **Problem**: `(dom-by-tag xml 'C:addressbook-multiget)` searches for literal `C:` prefix, not namespace. If client uses `D:`, `c:`, `card:`, or none, mock breaks. Tests pass while real-world prefix differs.
- **Fix**: Use namespace-aware lookup checking `{namespace}localname` plus prefix variants.

### H-CARDDAV-12. Mock returns 207 for `.well-known/carddav` instead of 301

- **File**: `ecard-carddav-mock.el#L246-L274`
- **RFC**: RFC 6764 §6
- **Confidence**: 90
- **Fix**: Mock should return 301 with `Location` header to `principal-path`. Forces client to implement redirect handling.

### H-CARDDAV-13. Mock `--handle-sync-collection` returns same token

- **File**: `ecard-carddav-mock.el#L509-L538`
- **RFC**: RFC 6578 §3.6
- **Confidence**: 95
- **Problem**: Mock cannot distinguish "no changes" from "everything changed". The entire incremental-sync code path is untested.
- **Fix**: Track per-resource sync-token versions; emit responses only for resources changed since supplied token. Emit `<status>HTTP/1.1 404 Not Found</status>` for tombstoned resources.

### H-CARDDAV-14. Sync index `prin1`/`read` of `cl-defstruct`s — fragile across upgrades

- **File**: `ecard-carddav-sync.el#L185-L203`
- **Confidence**: 80
- **Problem**: `prin1` produces `#s(ecard ...)`. If `ecard` ever changes slot count/order, serialized index becomes incompatible.
- **Fix**: Don't store parsed `ecard` in index — store `path → (etag mtime serialized-vcard-text)`. Add format version number.

### H-CARDDAV-15. `ecard-carddav-sync-conflict` shadows error-condition symbol

- **File**: `ecard-carddav-sync.el#L71`, `#L113-L144`
- **Confidence**: 100
- **Problem**: Same symbol used for `define-error` AND `defclass`. Brittle.
- **Fix**: Rename class to `ecard-carddav-sync-conflict-record` or rename error condition.

### H-CARDDAV-16. ETag string-trim doesn't handle weak ETags

- **File**: `ecard-carddav.el#L772, L805, L872`, `ecard-carddav-sync.el#L401, L489`
- **RFC**: RFC 7232 §2.3
- **Confidence**: 65
- **Problem**: `(string-trim etag "\"" "\"")` doesn't strip `W/` prefix. Weak ETag becomes `W/<value>`, never matches.
- **Fix**: Strip optional `W/` prefix before trimming quotes.

### H-CARDDAV-17. `ecard-carddav-sync-full` ignores XML parse errors as success

- **File**: `ecard-carddav-sync.el#L261-L293`
- **Confidence**: 75
- **Problem**: When `ecard-carddav-list-resources` returns nil (401, non-207), loop skipped, no error signaled, `last-sync-token`/`last-ctag` still updated. Next "incremental" sync thinks nothing changed.
- **Fix**: Distinguish "empty addressbook" from "list-resources failed". Signal on non-207 status.

### H-CARDDAV-18. XML CRLF normalization may strip vCard data

- **File**: `ecard-carddav.el#L419-L441`
- **RFC**: RFC 6352 §10.4
- **Confidence**: 85
- **Problem**: `xml-parse-region` normalizes CRLF to LF inside text content; decodes XML entities. vCards containing literal `&` or `<` in NOTE/FN round-trip incorrectly when fetched via multiget.
- **Fix**: Verify XML entity decoding doesn't double-decode vCard escape sequences. Handle line-ending detection from raw response buffer.

### H-CARDDAV-19. `ecard-carddav--get-http-header` is case-sensitive

- **File**: `ecard-carddav.el#L451-L459`
- **RFC**: RFC 7230 §3.2 (header names case-insensitive)
- **Confidence**: 95
- **Problem**: `etag` vs `ETag` vs `Etag` won't match. Some proxies normalize.
- **Impact**: ETag missing → no concurrency control on subsequent updates.
- **Fix**: `(let ((case-fold-search t)) (re-search-forward ...))`.

---

## HIGH Findings — Sync

### H-SYNC-1. Global `advice-add` on `url-http-create-request`

- **File**: `ecard-sync.el#L113`
- **Confidence**: 95
- **Problem**: Loading the package installs advice globally — affecting gnus, eww, package.el, gptel, mu4e OAuth, every other library that uses `url.el`.
- **Fix**:
  ```elisp
  (defmacro ecard-sync--with-url-fix (&rest body)
    `(unwind-protect
         (progn (advice-add 'url-http-create-request :around
                            #'ecard-sync--fix-multibyte-request)
                ,@body)
       (advice-remove 'url-http-create-request
                      #'ecard-sync--fix-multibyte-request)))
  ```
  Key by URL host so blast radius is limited.

### H-SYNC-2. REV always re-stamped — defeats timestamp-based merge

- **File**: `ecard-sync.el#L382, L588`
- **Confidence**: 90
- **Problem**: Fresh REV stamped every call. Meaningless for conflict detection. Other clients see stale-looking writes; mis-classify "us" as latest writer in their conflict logic.
- **Fix**: Only bump REV when merged vCard differs from cached server vCard. Use `equal` on sorted property lists.

### H-SYNC-3. Always-PUT with `prefer-local` silently destroys server changes

- **File**: `ecard-sync.el#L673-L682, L554-L590`
- **Confidence**: 90
- **Problem**: When `synced-time` or `rev-time` cannot be parsed (missing or malformed), falls back to `ecard-sync-prefer-local` (default `t`). User with rich data on server but stub headline locally loses server data on first sync.
- **Fix**: When `synced-time` is nil but `rev-time` exists, treat as "first contact" and prompt (or default to `prefer-server`). Better: three-way merge using cached ecard as common ancestor.

### H-SYNC-4. Empty-slot semantics destroy data

- **File**: `ecard-sync.el#L572-L580`
- **Confidence**: 90
- **Problem**: For mapped slots, merge picks *only* the preferred side; non-preferred discarded entirely. When preferred side is empty, other side is also discarded (`when value` skips). Server EMAIL with blank local + `prefer-local=t` = lost server email.
- **Fix**:
  ```elisp
  (value (or (if prefer-local local-normalized server-normalized)
             (if prefer-local server-normalized local-normalized)))
  ```

### H-SYNC-5. `ecard-sync-all-entries` walks headings without filtering

- **File**: `ecard-sync.el#L697-L715`
- **Confidence**: 85
- **Problem**: `re-search-forward org-heading-regexp` matches *every* heading. `* Notes` inside contact tree could be uploaded as vCard or hijack server contact named "Notes".
- **Fix**: Filter by tag (`:CONTACT:`), heading depth, or required property (`ID`/`EMAIL`/`PHONE`).

### H-SYNC-6. Errors swallowed without classification or back-off

- **File**: `ecard-sync.el#L707-L714`
- **Confidence**: 85
- **Problem**: 401 (auth fail) makes every entry "error", running entire loop with thousands of failed requests.
- **Fix**: Catch `ecard-carddav-http-error` specifically; on auth/server errors, abort. Log details to a buffer. Allow `C-g` to interrupt cleanly.

### H-SYNC-7. FN-fallback match silently rewrites org `:ID:`

- **File**: `ecard-sync.el#L636-L644, L685-L686`
- **Confidence**: 85
- **Problem**: When org `:ID:` lookup misses and FN-search finds a single match, org `:ID:` rewritten to server's UID without confirmation. org-roam links break.
- **Fix**: Require explicit `yes-or-no-p`. Log old UID into `OLD_ID:` or `:ALIASES:`. For multi-match, add `[None of these — create new]` choice.

### H-SYNC-8. `ecard-sync-entry` mutates buffer even when sync fails

- **File**: `ecard-sync.el#L676-L692`
- **Confidence**: 88
- **Problem**: `ecard-carddav-put-ecard` return value discarded. Server-side rewrite (normalized UID, rejected fields) not validated. SYNCED stamped locally as if all is well; next sync compares stale REV vs newer SYNCED → "prefer local" → re-overwrites server.
- **Fix**: Capture returned resource. Update resource cache. Copy server's REV into org entry, not local clock. Use `unwind-protect` only around buffer mutations.

---

## HIGH Findings — Org Integration

### H-ORG-1. Special chars in property values produce malformed Org

- **File**: `ecard-org.el#L420-L427`
- **Confidence**: 95
- **Problem**: `(cdr p)` interpolated raw into `:KEY: VALUE`. vCard `NOTE:Line1\nLine2` produces literal newline, breaking `:END:` parsing.
- **Fix**:
  ```elisp
  (defun ecard-org--escape-prop-value (s)
    (replace-regexp-in-string "[\r\n]+" " \\\\ " s))
  ```
  Or route NOTE into entry body (text after drawer).

### H-ORG-2. Heading text inserted unescaped

- **File**: `ecard-org.el#L421`
- **Confidence**: 90
- **Problem**: `(format "%s %s\n" stars fn)` writes FN directly. `FN:* Bob *` introduces stray asterisks/stat cookies/links/COMMENT prefixes.
- **Fix**: `(replace-regexp-in-string "[\r\n]" " " (replace-regexp-in-string "\\`\\*+ " "" fn))`.

### H-ORG-3. TYPE parameters reduced to first matching mapping

- **File**: `ecard-org.el#L191-L197, L286-L293`
- **Confidence**: 95
- **Problem**: `cl-every` with subset semantics — vCard EMAIL with `TYPE=home,pref` matches first mapping with subset (`home`). PREF, LANGUAGE, MEDIATYPE, ALTID, PID, secondary TYPE all dropped.
- **Fix**: Score matches by parameter specificity; pick most specific mapping (longest matching `target-params`). Treat `nil` target as lowest priority. Compare TYPE as set (split on `,`, `seq-set-equal-p`).

### H-ORG-4. Multi-value EMAIL_WORK collisions

- **File**: `ecard-org.el#L398-L417, L423-L426`
- **Confidence**: 95
- **Problem**: vCard with two `EMAIL;TYPE=work` produces two `:EMAIL_WORK:` lines. `org-entry-get` returns only first; second permanently lost.
- **Fix**: Use Org `:KEY+:` continuation syntax, or numbered suffixes (`EMAIL_WORK_2`). On import, read all matching properties via `(org-entry-get nil prop nil 'literal)`.

### H-ORG-5. `ecard-org--is-contact-p` returns truthy for string `"nil"`

- **File**: `ecard-org.el#L159-L166`
- **Confidence**: 85
- **Fix**:
  ```elisp
  (let ((v (org-entry-get nil "VCARD")))
    (and v (not (member (downcase v) '("" "nil" "false" "no" "off")))))
  ```

### H-ORG-6. `org-map-entries` doesn't honor caller's narrowing

- **File**: `ecard-org.el#L320-L357, L643-L654`
- **Confidence**: 80
- **Problem**: No `save-restriction` widening. Narrowed buffer silently exports only visible region despite docstring saying "all contacts in current buffer".
- **Fix**: `(org-with-wide-buffer ...)` or `(save-excursion (save-restriction (widen) ...))`.

### H-ORG-7. Import commands ignore caller's point — always append at `point-max`

- **File**: `ecard-org.el#L527-L532, L558-L563, L590-L595`
- **Confidence**: 95
- **Fix**: Either honor docstring (insert at point), or fix docstring to "appends to end of buffer".

### H-ORG-8. No UID generation — round-trip duplicates contacts

- **File**: `ecard-org.el#L256-L308`
- **RFC**: §6.7.6
- **Confidence**: 90
- **Fix**: Add `defcustom ecard-org-auto-generate-uid` (default t) calling `(org-id-get-create)` on Org→vCard before reading properties.

### H-ORG-9. BDAY/ANNIVERSARY/REV not converted between Org timestamps and RFC date format

- **File**: `ecard-org.el#L105-L107, L199-L238`
- **RFC**: §4.3
- **Confidence**: 85
- **Problem**: Direct string passthrough means Org `<1990-05-15 Wed>` writes verbatim into `BDAY:`, not RFC-compliant.
- **Fix**: Slot-aware converters: `org-time-string-to-time` → `format-time-string "%Y%m%d"` on export; on import detect `YYYYMMDD`/`YYYY-MM-DD`/`--MMDD`.

### H-ORG-10. LOCATION→GEO bug

- **File**: `ecard-org.el#L109`
- **RFC**: §6.5.2 — GEO is `geo:46.772673,-71.282945`
- **Confidence**: 85
- **Problem**: Mapping puts free-text `:LOCATION:` directly into GEO without conversion. Produces invalid vCard.
- **Fix**: Auto-detect `geo:` URIs vs free text; map free text elsewhere.

### H-ORG-11. X-* export path is dead code

- **File**: `ecard-org.el#L296-L306`
- **Confidence**: 95
- **Problem**: `ecard-add-property` signals `invalid-slot-name` for X-* symbols. `ecard-org-export-unknown-properties` either errors or does nothing.
- **Fix**: Use `:extended` slot directly:
  ```elisp
  (let* ((name (concat "X-ORG-" (upcase prop-name)))
         (prop (ecard-property :name name :value prop-value))
         (existing (ecard-extended vc)))
    (setf (ecard-extended vc) (append existing (list (cons name (list prop))))))
  ```

### H-ORG-12. Import does not iterate `:extended` properties

- **File**: `ecard-org.el#L398-L417`
- **Confidence**: 95
- **Problem**: `ecard-org-ecard-to-entry` only iterates slots from `ecard-org--get-reverse-mappings`. `:extended` never inspected — X-* properties on imported cards silently dropped.
- **Fix**: After dolist, iterate `(ecard-extended vc)` and emit each as `:X-NAME: value`.

### H-ORG-13. `ecard--slot-value` private API misuse + `ignore-errors`

- **File**: `ecard-org.el#L401`
- **Confidence**: 90
- **Fix**: Use `(ecard-get-property-values vc (upcase (symbol-name ecard-slot)))`. Drop `ignore-errors`.

### H-ORG-14. `ecard-org-import-file` broken for single-vCard files

- **File**: `ecard-org.el#L519-L535`
- **Confidence**: 95
- **Problem**: `ecard-compat-parse-file` returns `ecard` object (not list) for single vCard. `(length vcards)` on struct-as-vector produces meaningless number; `dolist` iterates over struct slots.
- **Fix**: Apply listp-coerce as buffer/region variants do.

### H-ORG-15. ADR component truncation via `OMIT-NULLS`

- **File**: `ecard-org.el#L233`
- **RFC**: §6.3.1 (7-component)
- **Confidence**: 95
- **Problem**: `(split-string value ";" t)` with OMIT-NULLS strips empty fields. `;;123 Main St;Springfield;IL;62701;USA` (7 components, 2 empty) becomes 5 components. Field positions shifted on re-emit — city becomes street, etc.
- **Fix**: Use `(split-string value ";")` without OMIT-NULLS. Pad/trim to 7 (ADR) or 5 (N).

### H-ORG-16. ADR mapping has no untyped fallback

- **File**: `ecard-org.el#L98-L99`
- **Confidence**: 90
- **Problem**: No `("ADDRESS" adr nil)`. Untyped vCard ADR has no mapping. On Org→vCard, `:ADR:` not in mapping table, ignored entirely.
- **Fix**: Add `("ADDRESS" adr nil)`.

### H-ORG-17. `interactive` LEVEL spec broken for plain `C-u`

- **File**: `ecard-org.el#L519, L576`
- **Confidence**: 80
- **Problem**: `"P"` makes raw prefix arg; plain `C-u` becomes `(4)`, falls through to `1`.
- **Fix**: Use `"p"` (numeric prefix) or post-process with `(prefix-numeric-value level)`.

### H-ORG-18. Org property inheritance not documented

- **File**: `ecard-org.el#L164-L165, L622-L632`
- **Confidence**: 75
- **Problem**: No documented decision; auto-detect could accept non-contact heading just because parent had `:EMAIL:`.
- **Fix**: Document policy; pass explicit INHERIT to `org-entry-get`. Add `defcustom ecard-org-inherit-properties`.

---

## HIGH Findings — UI / Display / Widget

### H-UI-1. `cl-lib` not required in display.el

- **File**: `ecard-display.el#L194, L370, L776, L923`
- **Confidence**: 90
- **Problem**: `cl-remove`, `cl-subseq`, `cl-remove-if`, `cl-every` used without `(require 'cl-lib)`. Works only via transitive require.
- **Fix**: Add `(require 'cl-lib)`.

### H-UI-2. `ecard-display-contact-mode` derives from `special-mode` then unsets read-only

- **File**: `ecard-display.el#L650-L658`
- **Confidence**: 95
- **Problem**: `(setq buffer-read-only nil)` after deriving from `special-mode` defeats safety. `setq` should be `setq-local`. `special-mode-map` keymap conflicts with editable widget fields.
- **Fix**: Derive from `fundamental-mode`. Use widget-keymap as keymap parent only.

### H-UI-3. No protection against killing buffer with unsaved modifications

- **File**: `ecard-display.el#L640-L675, L888-L895`
- **Confidence**: 95
- **Problem**: `kill-buffer-query-functions` not installed. `set-buffer-modified-p` never set on widget changes. `C-x k`, `kill-some-buffers`, `quit-emacs` all bypass the unsaved-changes check.
- **Fix**:
  ```elisp
  (add-hook 'kill-buffer-query-functions
            #'ecard-display-contact--maybe-confirm-kill nil t)
  ```
  Call `(set-buffer-modified-p t)` from `ecard-display-contact--on-change`.

### H-UI-4. Save round-trip via parse may discard widget edits

- **File**: `ecard-widget.el#L559-L564`
- **Confidence**: 75
- **Problem**: `setf (ecard-fn new-ecard) ...` on EIEIO accessors requires `gv-define-setter`. If absent, FN silently unchanged.
- **Fix**: Use `oset` directly. Verify all `setf` on `ecard-X` accessors are `gv`-supported.

### H-UI-5. Undo broken in widget buffer

- **File**: `ecard-widget.el#L389-L482`
- **Confidence**: 90
- **Problem**: `erase-buffer` + `widget-create` repeatedly fills undo list with widget construction junk.
- **Fix**: Wrap construction in `(let ((buffer-undo-list t)) ...)`.

### H-UI-6. `ecard-widget-modified-p` is O(n) per keystroke

- **File**: `ecard-widget.el#L627-L633`
- **Confidence**: 90
- **Problem**: Each keystroke serializes both ecards (O(properties) per keystroke).
- **Fix**: Track buffer-local `ecard-widget--dirty` flag set on first change; clear on save/revert.

### H-UI-7. TEL TYPE values hardcoded English; no multi-value

- **File**: `ecard-widget.el#L230, L250, L286-L288`
- **RFC**: RFC 6350 lines 3722-3735
- **Confidence**: 85
- **Problem**: `("work" "home" "cell" "fax" "other")`. RFC defines TEL TYPEs as `text`, `voice`, `fax`, `cell`, `video`, `pager`, `textphone`. RFC expects multi-TYPE. `"other"` not registered. Saving destroys multi-typed entries.
- **Fix**: Allow multi-select (`checklist`). Use registered TYPE list. Preserve unrecognized incoming TYPEs.

### H-UI-8. Widget save loses non-TYPE parameters

- **File**: `ecard-widget.el#L536, L500-L504, L514-L518`
- **Confidence**: 90
- **Problem**: When extracting from widgets, parameters reconstructed solely from TYPE menu. PREF, LABEL, ALTID, LANGUAGE, GEO, TZ, MEDIATYPE all dropped on save.
- **Fix**: Capture original `parameters` alist when iterating original properties; merge user TYPE change into copy.

### H-UI-9. Tabulated-list column widths are character-counts

- **File**: `ecard-display.el#L115-L116, L214-L216, L315-L317`
- **Confidence**: 80
- **Problem**: CJK glyphs occupy 2 columns; widths in characters break alignment.
- **Fix**: Use `truncate-string-to-width` with `string-width` before populating.

### H-UI-10. `ecard-display--get-fn` falls back to "Unknown" silently

- **File**: `ecard-display.el#L433-L440`
- **Confidence**: 80
- **Fix**: Cascade to N-derived name (given+family), then ORG, then UID, then "Unknown".

### H-UI-11. `ecard-display-contact--render` is dead code with broken keymap

- **File**: `ecard-display.el#L682-L811`
- **Confidence**: 90
- **Problem**: 130-line function never called; widget path used instead. Calls `(use-local-map ecard-display-contact-mode-map)` overriding `define-derived-mode`'s keymap.
- **Fix**: Delete.

### H-UI-12. `ecard-widget--widgets` mixes widgets and counts; brittle

- **File**: `ecard-widget.el#L242, L262, L321, L366, L488-L490`
- **Confidence**: 80
- **Problem**: `email-count`/`tel-count` entries store raw integer not widget. `widgetp` check guards reads but data structure conflates types.
- **Fix**: Use `cl-loop for prop in props for idx from 0 ...` for clarity. Or struct with named fields.

### H-UI-13. `customize-save-variable` synchronous on user action

- **File**: `ecard-display.el#L179-L182, L193-L196`
- **Confidence**: 85
- **Problem**: Adding/deleting server immediately rewrites custom-file with no confirmation. Users with hand-written init files get surprising dialogue or fail silently.
- **Fix**: Require explicit confirmation. Gate behind `defcustom ecard-display-persist-server-changes`. Or write to dedicated package state file.

### H-UI-14. PHOTO/LOGO/SOUND not displayed; no remote-fetch security guidance

- **File**: `ecard-display.el` (entire file)
- **Confidence**: 95
- **Problem**: PHOTO, LOGO, SOUND properties absent from rendering. If added later, naive remote URI fetch leaks user's IP and cookies.
- **Fix**: Document non-display in commentary. When implemented, default to NOT fetching remote URIs; require user-confirm via `ecard-display-fetch-remote-photos` (default nil). Render `data:` URIs with `create-image` + `image-type-from-data`. Mask KEY contents.

---

## HIGH Findings — Tools / Adapter

### H-TOOLS-1. TYPE param losslessness — multi-value collapsed

- **File**: `ecard-tools-adapter.el#L355-L367, L373-L386, L394-L411, L484-L513`
- **RFC**: RFC 6350 §5.6
- **Confidence**: 92
- **Problem**: Accessor reads `(assoc "TYPE" params)`, single string. Setter emits single `("TYPE" . ,(symbol-name type))`. Roundtripping `TEL;TYPE=work,voice;PREF=1:+1...` collapses; PREF/ALTID/MEDIATYPE/LABEL/GEO/TZ all dropped.
- **Fix**: Setters preserve `:params` if present; merge TYPE only when user did not supply explicitly. Store TYPE as list of symbols.

### H-TOOLS-2. Group prefix not preserved across adapter boundary

- **File**: `ecard-tools-adapter.el#L350-L411, L484-L534`
- **Confidence**: 95
- **Problem**: `:group` slot exists in `ecard-property` but accessors don't read it; setters never set it. `item1.EMAIL;TYPE=work:foo@bar` loses `item1.` prefix. `ecard-tools-fix-sunshine-obsolete` operates on Apple X-ABLABEL pairing — exactly the data this destroys.
- **Fix**: Add `:group` slot to `ecard-tools-email/tel/adr` structs. Copy/restore in accessor/setter.

### H-TOOLS-3. `ecard-tools-merge-vcards` aliasing bug

- **File**: `ecard-tools-adapter.el#L702`
- **Confidence**: 80
- **Problem**: `ecard-tools-vcard-copy` is `defalias`-d to `ecard-tools--copy-vcard-adapter` which uses `ecard--slot-value` / `ecard--set-slot-value` — copies *list references*, not deep copies. Mutations on `merged` mutate `vcard1`.
- **Fix**: `(copy-tree value)` per slot. Note `copy-tree` won't deep-copy `ecard-property` EIEIO objects; need explicit reconstruction or `clone` per element.

### H-TOOLS-4. `setf` setter signature inverted relative to gv convention

- **File**: `ecard-tools-adapter.el#L552-L581`
- **Confidence**: 85
- **Problem**: Underlying setters call `ecard-set-property` which collapses multi-cardinality slots — properties with cardinality `*` (URL, ORG, NICKNAME, CATEGORIES, NOTE, TITLE, ROLE, RELATED, MEMBER, IMPP, GEO, TZ, KEY, LANG) silently truncated to one entry.
- **Fix**: Use `ecard-add-property` for `*` cardinality slots.

### H-TOOLS-5. Empty-value filtering inconsistent

- **File**: `ecard-tools-adapter.el#L169-L213, L454-L478`
- **Confidence**: 90
- **Problem**: Recent fix added empty-string filtering for EMAIL/TEL only. ORG, TITLE, NOTE, URL, BDAY accept and store empty strings. `ecard-tools--is-junk-vcard-p` cannot detect empty-valued ORG.
- **Fix**:
  ```elisp
  (defun ecard-tools--non-empty-p (v)
    (cond ((null v) nil)
          ((stringp v) (not (string-empty-p v)))
          ((listp v) (cl-some #'ecard-tools--non-empty-p v))
          (t t)))
  ```
  Centralize in helper; apply to all setters. Optional `ecard-tools-strict-empty-filter` defcustom.

---

## HIGH Findings — Security

### H-SEC-1. OpenAI/Serper/Tavily API keys as `defcustom string`

- **File**: `ecard-tools.el#L73-L96, L911-L928`
- **Confidence**: 95
- **Problem**: User touching them via `M-x customize-variable` writes the key to `custom-file`. The OpenAI key is also embedded directly into Authorization header with no scrubbing.
- **Fix**: Replace with function-returning-string or auth-source lookup. Mark `defcustom` with `:risky t`. Document warning against `customize-set-variable`.

### H-SEC-2. OAuth2 tokens stored without redaction

- **File**: `ecard-carddav-auth.el#L205-L298`
- **Confidence**: 87
- **Problem**: `client-secret`, `access-token`, `refresh-token` as plain string slots. Flow through `oref`/`prin1` paths, error messages, cache index.
- **Fix**: Implement secret slots as opaque accessors via closure. Override `cl-print-object` for auth class to print `<redacted>`. Or store tokens via auth-source.

### H-SEC-3. auth-source lookup uses fixed port 443

- **File**: `ecard-carddav-auth.el#L302-L324`
- **Confidence**: 90
- **Problem**: Non-standard ports (`:8443`, `:8080`) silently fail to find credential. Drives users to plaintext config.
- **Fix**: `(or (url-port (url-generic-parse-url (oref server url))) 443)`. Support `:port "carddav"` symbolic ports.

### H-SEC-4. No retry on 401/403; auth refresh path never invoked

- **File**: `ecard-carddav.el#L494-L526`
- **Confidence**: 85
- **Problem**: `ecard-carddav--request-with-retry` retries 5xx but treats 401/403 as terminal. Never calls `ecard-carddav-auth-refresh`.
- **Fix**: After 401, attempt refresh once and retry.

---

## HIGH Findings — Performance

### H-PERF-1. O(n²) parser property accumulation

- **File**: `ecard.el#L633-L663`
- **Confidence**: 95
- **Problem**: `(append current (list prop))` per parsed line copies entire existing slot. 100 EMAIL lines → ~5000 cons cells.
- **Fix**: Use `nconc`/push-then-reverse, or `(setf ... (cons prop existing))` plus final `nreverse`.

### H-PERF-2. O(n²) line folding via per-character `concat`

- **File**: `ecard.el#L665-L693`
- **Confidence**: 95
- **Problem**: Per-character `(encode-coding-string (string char) 'utf-8)` plus `(setq current-line (concat current-line char-str))`. 5KB NOTE: ~12MB allocations. PHOTO data URIs (50-200KB) catastrophic.
- **Fix**: Encode whole line to UTF-8 bytes once; walk byte indices; decode each chunk. Or accumulate in list and `apply #'concat (nreverse parts)`.

### H-PERF-3. Widget re-serializes both ecards on every keystroke

- **File**: `ecard-widget.el#L627-L633` invoked from `ecard-display.el#L677-L680`
- **Confidence**: 100
- **Problem**: Every editable-field change triggers full serialize. Combined with H-PERF-2, ~50ms per keystroke; with PHOTO inline → seconds.
- **Fix**: Cache original serialized form once. Use widget-level dirty-tracking. Throttle/debounce with `run-with-idle-timer`.

### H-PERF-4. Synchronous `url-retrieve-synchronously` everywhere

- **File**: `ecard-carddav.el#L461-L492`
- **Confidence**: 100
- **Problem**: All HTTP I/O blocks Emacs. No keep-alive (`url-http-attempt-keepalives nil`) → each request re-establishes TCP+TLS.
- **Fix**: Convert to async via `url-retrieve` + callback. Enable keep-alive. Show progress reporter.

### H-PERF-5. O(n²) `append` chain in widget creation

- **File**: `ecard-widget.el#L235-L455`
- **Confidence**: 90
- **Problem**: `(setq widgets (append <new> widgets))` per section. Inside helpers, per-section construction is O(k²).
- **Fix**: Use `nconc` (mutates new, not old) or `push` per pair.

### H-PERF-6. O(n²) value parsers via `concat`-in-loop

- **File**: `ecard.el#L327-L453`
- **Confidence**: 90
- **Problem**: `ecard--unescape-value`, `ecard--split-text-list`, `ecard--split-on-unescaped-semicolon`, `ecard--split-parameters` all do `(setq current (concat current (string char)))`. NOTE 5KB → ~25M operations.
- **Fix**: Push each character onto list, `(apply #'concat (nreverse chars))`. The pattern already used correctly in `ecard-compat--decode-quoted-printable`.

### H-PERF-7. O(n²) serializer

- **File**: `ecard.el#L949-L970, L717-L724`
- **Confidence**: 95
- **Problem**: Both serialize and inner `--serialize-properties` do `(setq lines (append lines ...))`. 1000-card file → ~5M cons-cell copies.
- **Fix**: Push/reverse, or build into temp buffer with `insert` + `buffer-string`.

---

## MEDIUM Findings

### M-CORE: Core (`ecard.el`)

- **M-CORE-1**. PREF accepts exponent notation (`1e2`); ABNF forbids — `ecard.el#L728-L752`. Match against `\\`(?:[1-9][0-9]?\\|100\\)\\'` regex.
- **M-CORE-2**. PID parameter not validated — no validator in file. Add `ecard--validate-pid-parameters`.
- **M-CORE-3**. CATEGORIES/NICKNAME single-string serialization escapes commas — `ecard.el#L703-L709`. Normalize in `ecard-create`/`ecard-set-property`.
- **M-CORE-4**. Cardinality-1 enforcement aborts mid-parse — `ecard.el#L658-L662`. Add `defcustom ecard-strict-cardinality`.
- **M-CORE-5**. BEGIN/END/VERSION pass through string-match-p without group-prefix check — `ecard.el#L823, L831, L867-L873`. Anchor regex; reject group-prefixed.
- **M-CORE-6**. `(require 'eieio)` retained — `ecard.el#L46`. Remove.

### M-COMPAT: Compatibility (`ecard-compat.el`)

- **M-COMPAT-1**. QP decode: malformed `=XY` (non-hex) injects NUL — `ecard-compat.el#L126`. Validate with `(string-match-p "\\`[0-9A-Fa-f][0-9A-Fa-f]\\'" hex)`.
- **M-COMPAT-2**. Group prefix lost on cardinality-replaced singletons — `ecard-compat.el#L394, L482-L490`.
- **M-COMPAT-3**. `ecard-compat-parse-multiple` rejoins with `\n` instead of `\r\n` — `ecard-compat.el#L584`.
- **M-COMPAT-4**. vCard 3.0 `TYPE=PREF` mapping breaks 4.0 PREF semantics — `ecard-compat.el#L67-L83, L189-L196`. Convert to `PREF=1` parameter on 4.0.
- **M-COMPAT-5**. CHARSET conversion misses `iso8859-1` (no hyphen variant) — `ecard-compat.el#L162-L173`.
- **M-COMPAT-6**. `condition-case ... (error ...)` catches everything — multiple lines.

### M-CARDDAV: CardDAV

- **M-CARDDAV-1**. `text/vcard` content-type matching too lenient — `ecard-carddav.el#L763`. Use `\\`text/v[Cc]ard\\(?:;\\| *$\\|$\\)`.
- **M-CARDDAV-2**. `ecard-carddav--resolve-url` mishandles `..` and protocol-relative — `ecard-carddav.el#L696-L714`. Use `url-expand-file-name`.
- **M-CARDDAV-3**. Sync uses empty-string sync-token — `ecard-carddav-sync.el#L350`. Emit `<sync-token/>` self-closing.
- **M-CARDDAV-4**. `ecard-carddav-list-resources` Depth: 1 without `allprop` or restricting to addressbook — `ecard-carddav.el#L725-L731`.
- **M-CARDDAV-5**. `ecard-carddav-multiget-resources` doesn't escape XML in paths properly — inconsistent escaping helpers. Use `xml-escape-string` consistently.
- **M-CARDDAV-6**. Mock `--handle-request` reads `url-request-method` as free variable — `ecard-carddav-mock.el#L596`. Document dependency.
- **M-CARDDAV-7**. Mock can be left installed if test fails — `ecard-carddav-mock.el#L713-L728`. Add `ecard-carddav-mock-with-server` macro with `unwind-protect`.
- **M-CARDDAV-8**. Cache file path collision — `ecard-carddav-sync.el#L148-L153`. Use `secure-hash 'sha256 path`.
- **M-CARDDAV-9**. `xml-parse-region` lacks DTD/entity hardening — billion-laughs DoS. Switch to `libxml-parse-xml-region` or scan for `<!ENTITY`/`<!DOCTYPE`.

### M-SYNC: Sync

- **M-SYNC-1**. No file/buffer locking — concurrent Emacs sessions corrupt org buffer. Use `atomic-change-group` and snapshot point-marker.
- **M-SYNC-2**. No atomic save / write-back to org — `ecard-sync.el#L389-L468`. Wrap mutations in `atomic-change-group`.
- **M-SYNC-3**. REV timestamp UTC vs SYNCED parsed local — `ecard-sync.el#L382, L588`. Persist SYNCED in UTC.
- **M-SYNC-4**. `defcustom ecard-sync-server` type `sexp` defeats Customize — `ecard-sync.el#L124-L130`. Use proper plist type.
- **M-SYNC-5**. Plaintext password support via plist — `ecard-sync.el#L175-L179`. Document auth-source route.
- **M-SYNC-6**. No deletion semantics — local deletes never propagate; server deletes resurrected. Implement tombstone tag.
- **M-SYNC-7**. `ecard-sync--ensure-resources` loads everything into memory. Two-tier cache: list resources lightly first; fetch lazily by ETag.
- **M-SYNC-8**. No persistent state — sync token / ctag never used. Persist in `~/.emacs.d/ecard-sync-state.el`.
- **M-SYNC-9**. Resource path construction with `urn:uuid:` UIDs — `ecard-sync.el#L676-L678`. Use `(url-hexify-string uid)`.

### M-ORG: Org integration

- **M-ORG-1**. `mapconcat #'identity ... ";"` doesn't respect `\;` escaping in components — `ecard-org.el#L210-L213, L221-L233`.
- **M-ORG-2**. Docstring says "vCard 3.0 format data" but library is 4.0-only — `ecard-org.el#L437`.
- **M-ORG-3**. No special-character escaping in property values — `ecard-org.el#L420-L427`.
- **M-ORG-4**. `ecard-org-buffer-to-vcards` ignores narrowing — `ecard-org.el#L320-L326`.
- **M-ORG-5**. FN derivation strips tags — bidirectional fidelity loss.
- **M-ORG-6**. No buffer-mode check on import targets — `ecard-org.el#L527-L532, L558-L563, L590-L595`. `(unless (derived-mode-p 'org-mode) (user-error ...))`.
- **M-ORG-7**. Import inserts at `point-max`, not point — same lines.
- **M-ORG-8**. CATEGORIES vs Org's native `:CATEGORY:` — alias both or document.
- **M-ORG-9**. `save-match-data` missing in regex helpers.

### M-UI: UI / Display / Widget

- **M-UI-1**. Tabulated-list pagination breaks sort invariant — `ecard-display.el#L412-L427`.
- **M-UI-2**. `ecard-display--generate-uuid` non-cryptographic — `ecard-display.el#L1007-L1014`. Use `secure-hash 'sha256` with proper RFC 4122 v4 nibble.
- **M-UI-3**. `ecard-display--clone-ecard` does serialize→parse round-trip — `ecard-display.el#L994-L1005`. Use real deep clone.
- **M-UI-4**. `ecard-display-contacts-back` always returns to server list — `ecard-display.el#L628-L636`.
- **M-UI-5**. No `defface` definitions — both files. Add ecard-display-header-face etc.
- **M-UI-6**. Mode-line lighter doesn't show modified state — `ecard-display.el#L650`.
- **M-UI-7**. Address parameter list construction loses non-TYPE — `ecard-widget.el#L536, L500-L504, L514-L518`.
- **M-UI-8**. `ecard-display-contacts-add` always TYPE=work — `ecard-display.el#L578-L592`. Prompt for type.
- **M-UI-9**. `ecard-widget-create` doesn't unbind old widgets — `ecard-widget.el#L389-L396`.

### M-TOOLS: Tools / Adapter

- **M-TOOLS-1**. No autoloads on public commands — both files entirely.
- **M-TOOLS-2**. Competing/duplicated parsing API — `ecard-tools-adapter.el#L622-L691`. Delete minimal-vcard fallback.
- **M-TOOLS-3**. `ecard-tools-add-uids` calls broken extended-property setter — `ecard-tools.el#L274-L275`.
- **M-TOOLS-4**. `condition-case` catches generic `error` masking bugs — multiple lines.
- **M-TOOLS-5**. `ecard-tools-vcard-categories` data shape inconsistent with setter — `ecard-tools-adapter.el#L341-L348, L479-L482`.

### M-PERF: Performance

- **M-PERF-1**. `ecard--escape-value` runs four full passes — `ecard.el#L414-L422`. Single regex with lambda replacement.
- **M-PERF-2**. `ecard-compat--encode-quoted-printable` O(n²) — `ecard-compat.el#L652-L662`. Push to list, `apply #'concat (nreverse parts)`.
- **M-PERF-3**. `ecard-sync--find-resource-by-uid/-by-fn` O(n) over full multiget — `ecard-sync.el#L488-L510`. Hash table by UID; CardDAV `addressbook-query` REPORT with UID filter.
- **M-PERF-4**. `ecard-tools-merge-vcards` rebuilds with `append` — `ecard-tools-adapter.el#L697-L780`.
- **M-PERF-5**. `ecard--find-value-separator` re-walks string — `ecard.el#L493-L571`.

---

## LOW Findings

- **L-CORE-1**. `ecard-property` constructor name shadows function — `ecard.el#L64-L83`.
- **L-CORE-2**. `ecard--slot-value` returns nil; `--set-slot-value` signals — asymmetric.
- **L-CORE-3**. `define-error` calls lack parent symbol; introduce `'ecard-error` — `ecard.el#L57-L58`.
- **L-CORE-4**. `invalid-slot-name` signaled but never `define-error`'d — `ecard.el#L284`.
- **L-CORE-5**. `ecard--fold-line` walks char-by-char — performance.
- **L-CORE-6**. Group case-insensitivity loses original case — `ecard.el#L581, L711`.
- **L-CORE-7**. Public helpers lack autoload cookies — `ecard.el#L1127-L1169`.
- **L-COMPAT-1**. `setq encoded = (concat ...)` O(n²) in QP encoder.
- **L-COMPAT-2**. `append`-in-loop O(n²) in serializer — `ecard-compat.el#L783, L792, L802, L833, L839, L842`.
- **L-COMPAT-3**. `VALUE` parameter uppercased — `ecard-compat.el#L697-L698`.
- **L-COMPAT-4**. Dropped property message goes to `*Messages*` only — no aggregate report.
- **L-COMPAT-5**. Multi-card splitter doesn't handle truncated final card.
- **L-CARDDAV-1**. `ecard-carddav-change-uid` `ignore-errors` swallows quit — `ecard-carddav.el#L986-L987`.
- **L-CARDDAV-2**. `ecard-carddav--xml-escape-string` doesn't escape apostrophes.
- **L-CARDDAV-3**. Mock OPTIONS DAV: 1, 2, 3 — should be 1, 3.
- **L-SYNC-1**. `ecard-sync-org-to-ecard` is `interactive` but unusable interactively.
- **L-SYNC-2**. `ecard-sync-entry` mutates buffer when nothing changed — bloats undo.
- **L-SYNC-3**. FN search case-insensitive only on ASCII (Turkish `İ`) — `ecard-sync.el#L508-L509`.
- **L-SYNC-4**. `ecard-sync--clean-string` regex misses NBSP, C0 controls.
- **L-SYNC-5**. `ecard-sync--debug` builds format string at every call.
- **L-ORG-1**. `ecard-property-value`/`-parameters` not `(declare-function ...)`'d.
- **L-ORG-2**. `ecard-org-import-buffer` naming confuses source vs destination.
- **L-ORG-3**. `:VCARD: t` is not org-contacts convention.
- **L-UI-1**. `defalias` indirection on refresh — `ecard-display.el#L146-L147`.
- **L-UI-2**. `goto-char (point-min)` clobbers cursor restoration — `ecard-widget.el#L481`.
- **L-UI-3**. `make-string 60 ?=` fixed-width — `ecard-display.el#L691, L807`.
- **L-UI-4**. Shadowed `start-time` variable — `ecard-display.el#L385-L431`.
- **L-TOOLS-1**. `ecard-tools-tel--valid-phone-p` regex too permissive/restrictive.
- **L-TOOLS-2**. File header convention deviations.
- **L-TOOLS-3**. `mapconcat 'identity` should be `string-join` — `ecard-tools.el#L539`.
- **L-TOOLS-4**. `ecard-tools-vcard-properties` misleading name (returns extended).
- **L-SEC-1**. User-Agent leaks tool name/version unconditionally — `ecard-carddav.el#L101-L104`.
- **L-SEC-2**. `ecard-tools-write-file` accepts arbitrary paths — assert `(file-in-directory-p)`.
- **L-PERF-1**. `ecard-display--get-fn`/`-get-first-email`/`-get-first-tel` mix `oref` and accessor styles — `ecard-display.el#L433-L458`.

---

## Cross-Cutting Recommendations

### CC-1. Value-type dispatch table

Most CRITICAL serialization bugs trace to one root cause: parser/serializer treats all values as TEXT.

**Action**: Define a single `(name → value-type)` table consulted by escape/unescape/format. RFC 6350 §6 enumerates the value type for every property. Implement dispatch once; fixes C2, C3, M-CORE-3, several MEDIUMs.

```elisp
(defconst ecard--property-value-types
  '(("FN" . text) ("N" . compound) ("ADR" . compound)
    ("URL" . uri) ("MEMBER" . uri) ("KEY" . uri-or-text)
    ("BDAY" . date-and-or-time) ("REV" . timestamp)
    ("CATEGORIES" . text-list) ("NICKNAME" . text-list)
    ;; ... full list per RFC 6350 §6
    ))
```

### CC-2. ETag end-to-end audit

CardDAV layer plumbs ETags but sync layer drops them.

**Action**: Single audit pass — every PUT carries the most recent ETag; every create-PUT carries `If-None-Match: *`. Eliminates lost-update class.

### CC-3. Secrets never in `defcustom`

Audit every `defcustom :type 'string` slot named `password`, `token`, `secret`, `api-key`.

**Action**: Replace with `:type 'function` (callable returning secret) and document `auth-source` as path of least friction. Mark `:risky t` to prevent persistence to custom-file.

### CC-4. Standardize push/nreverse pattern

Regex-based audit across the package would convert dozens of O(n²) `(setq xs (append xs (list y)))` patterns to O(n).

**Action**: One commit normalizing accumulation patterns. Existing parser sometimes does this correctly (line unfold) and sometimes doesn't.

### CC-5. Tighten the mock server

Mock leniency hides real-server strictness (RFC 6764 redirects, namespace prefixes, `Depth` enforcement).

**Action**: Tests pass against the mock that would fail against Apple/Google/SabreDAV. Tighten mock to match the strictest real server. Add `ecard-carddav-mock-with-server` macro using `unwind-protect`.

### CC-6. Update RFC-COMPLIANCE-REPORT.md

The existing "100% RFC 6350 compliance" claim is misleading. Three CRITICAL spec violations exist in serialization alone.

**Action**: Pin REVIEW-FINDINGS.md alongside RFC-COMPLIANCE-REPORT.md. Track remediation explicitly. Avoid claiming compliance until C1-C8 fixed.

### CC-7. Test suite gaps

The 460-test suite covers happy-path round-trips but doesn't:
- Test against the RFC's ABNF
- Probe URI/date types for over-escaping
- Fuzz boundaries (CRLF vs LF, quoted parameter values, embedded escapes)
- Test multi-byte (CJK, emoji) in line folding
- Test malformed input (defensive parsing)
- Test concurrent CardDAV writes (412 handling)

**Action**: Add targeted tests for each CRITICAL/HIGH finding above.

---

## Implementation Priority Recommendation

### Phase 1 (Data Safety) — Ship immediately

1. C9 + C10 + C11: ETag/`If-Match`/`If-None-Match` everywhere
2. C12: UID-by-property matching
3. C13: `ecard-sync-all-entries` progress assertion
4. C15: Widget save preserves non-displayed slots
5. C7: Stop downgrading 4.0 to 3.0

### Phase 2 (Spec Compliance) — Ship before any external sharing

1. C1: Line unfolding fix
2. C2 + C3: Value-type dispatch (CC-1)
3. C4 + C5 + C6: QP / charset / byte semantics

### Phase 3 (Security) — Ship before recommending package

1. C14: No plaintext passwords in custom-file
2. C16 + C17: HTTPS scheme + TLS verification
3. H-CARDDAV-7: Strip auth on cross-origin redirect
4. H-CARDDAV-8: Cache index validation
5. H-SEC-1: API keys via auth-source

### Phase 4 (Functional Correctness)

All HIGH findings module-by-module.

### Phase 5 (Quality / Polish)

MEDIUM findings, performance work (CC-4), test gaps (CC-7).

---

**Generated:** 2026-04-28 from 9 parallel agent reviews (all Opus 4.7), with 4 reviews re-run for explicit Opus verification. Findings consolidated from both passes.
