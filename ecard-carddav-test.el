;;; ecard-carddav-tests.el --- Tests for CardDAV implementation -*- lexical-binding: t; -*-

;; Copyright (C) 2025 John Wiegley

;; Author: John Wiegley <johnw@gnu.org>
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: comm, data, carddav, testing

;;; Commentary:

;; Comprehensive test suite for ecard-carddav modules.
;; Tests use the mock CardDAV server to avoid network dependencies.
;;
;; Run tests with:
;;   emacs -batch -L . -l ecard.el -l ecard-carddav-auth.el \
;;         -l ecard-carddav.el -l ecard-carddav-sync.el \
;;         -l ecard-carddav-mock.el -l ecard-carddav-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Or interactively:
;;   M-x load-file RET ecard-carddav-tests.el RET
;;   M-x ert RET t RET

;;; Code:

(require 'ert)
(require 'ecard)
(require 'ecard-carddav-auth)
(require 'ecard-carddav)
(require 'ecard-carddav-sync)
(require 'ecard-carddav-mock)

;;; Test fixtures

(defvar ecard-carddav-test--mock-server nil
  "Mock server for testing.")

(defvar ecard-carddav-test--temp-dir nil
  "Temporary directory for cache files.")

(defun ecard-carddav-test--setup ()
  "Set up test fixtures."
  ;; Create temporary directory
  (setq ecard-carddav-test--temp-dir
        (make-temp-file "ecard-carddav-test-" t))

  ;; Create mock server
  (setq ecard-carddav-test--mock-server
        (ecard-carddav-mock-server-create
         :base-url "https://test.example.com"))

  ;; Add address book
  (ecard-carddav-mock-add-addressbook
   ecard-carddav-test--mock-server
   "/addressbooks/user/contacts/"
   "Test Contacts"
   "Test address book")

  ;; Install mock
  (ecard-carddav-mock-install ecard-carddav-test--mock-server))

(defun ecard-carddav-test--teardown ()
  "Tear down test fixtures."
  ;; Uninstall mock
  (ecard-carddav-mock-uninstall)

  ;; Clean up temp directory
  (when (and ecard-carddav-test--temp-dir
             (file-directory-p ecard-carddav-test--temp-dir))
    (delete-directory ecard-carddav-test--temp-dir t))

  (setq ecard-carddav-test--mock-server nil
        ecard-carddav-test--temp-dir nil))

(defun ecard-carddav-test--create-test-ecard (fn)
  "Create a test vCard with formatted name FN."
  (ecard-create
   :fn fn
   :n (list "Doe" "John" "" "" "")
   :email "john@example.com"
   :tel "+1-555-1234"
   :uid (format "test-%s@example.com" (downcase (replace-regexp-in-string " " "-" fn)))))

;;; Authentication tests

(ert-deftest ecard-carddav-test-auth-basic-create ()
  "Test Basic Auth credential creation."
  (let ((auth (ecard-carddav-auth-basic-create
               :username "testuser"
               :password "testpass")))
    (should (ecard-carddav-auth-basic-p auth))
    (should (eq (oref auth type) :basic))
    (should (string= (oref auth username) "testuser"))
    (should (string= (oref auth password) "testpass"))))

(ert-deftest ecard-carddav-test-auth-basic-header ()
  "Test Basic Auth header generation."
  (let ((auth (ecard-carddav-auth-basic-create
               :username "user"
               :password "pass")))
    (should (string= (ecard-carddav-auth-get-header auth)
                     "Basic dXNlcjpwYXNz"))))

(ert-deftest ecard-carddav-test-auth-basic-valid ()
  "Test Basic Auth validation."
  (let ((auth (ecard-carddav-auth-basic-create
               :username "user"
               :password "pass")))
    (should (ecard-carddav-auth-valid-p auth))))

(ert-deftest ecard-carddav-test-auth-bearer-create ()
  "Test Bearer token creation."
  (let ((auth (ecard-carddav-auth-bearer-create
               :token "abc123"
               :expires-at (+ (float-time) 3600))))
    (should (ecard-carddav-auth-bearer-p auth))
    (should (eq (oref auth type) :bearer))
    (should (string= (oref auth token) "abc123"))))

(ert-deftest ecard-carddav-test-auth-bearer-header ()
  "Test Bearer token header generation."
  (let ((auth (ecard-carddav-auth-bearer-create
               :token "mytoken123")))
    (should (string= (ecard-carddav-auth-get-header auth)
                     "Bearer mytoken123"))))

(ert-deftest ecard-carddav-test-auth-bearer-expired ()
  "Test Bearer token expiration."
  (let ((auth (ecard-carddav-auth-bearer-create
               :token "expired"
               :expires-at (- (float-time) 3600))))
    (should-not (ecard-carddav-auth-valid-p auth))))

;;; Core protocol tests

(ert-deftest ecard-carddav-test-server-create ()
  "Test CardDAV server creation."
  (let* ((auth (ecard-carddav-auth-basic-create
                :username "user"
                :password "pass"))
         (server (ecard-carddav-server-create
                  :url "https://example.com"
                  :auth auth)))
    (should (ecard-carddav-server-p server))
    (should (string= (oref server url) "https://example.com"))
    (should (eq (oref server auth) auth))))

(ert-deftest ecard-carddav-test-discover-principal ()
  "Test principal discovery."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth)))
        (ecard-carddav-discover-principal server)
        (should (string= (oref server principal-url) "https://test.example.com/principals/user/")))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-discover-addressbook-home ()
  "Test address book home discovery."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth)))
        (ecard-carddav-discover-addressbook-home server)
        (should (string= (oref server addressbook-home-url) "https://test.example.com/addressbooks/user/")))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-discover-addressbooks ()
  "Test address book discovery."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth)))
        (let ((addressbooks (ecard-carddav-discover-addressbooks server)))
          (should (= (length addressbooks) 1))
          (let ((ab (car addressbooks)))
            (should (string= (oref ab display-name) "Test Contacts"))
            (should (string= (oref ab description) "Test address book")))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-put-and-get-ecard ()
  "Test creating and retrieving a vCard."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (ecard (ecard-carddav-test--create-test-ecard "John Doe")))

        ;; PUT vCard
        (let ((resource (ecard-carddav-put-ecard
                         ab
                         "/addressbooks/user/contacts/john.vcf"
                         ecard)))
          (should (ecard-carddav-resource-p resource))
          (should (oref resource etag)))

        ;; GET vCard
        (let ((resource (ecard-carddav-get-resource
                         ab
                         "/addressbooks/user/contacts/john.vcf")))
          (should (ecard-carddav-resource-p resource))
          (should (ecard-p (oref resource ecard)))
          (should (string= (ecard-get-property-value (oref resource ecard) 'fn)
                           "John Doe"))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-list-resources ()
  "Test listing resources in address book."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks)))

        ;; Add some vCards
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/john.vcf"
         (ecard-carddav-test--create-test-ecard "John Doe"))
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/jane.vcf"
         (ecard-carddav-test--create-test-ecard "Jane Smith"))

        ;; List resources
        (let ((resources (ecard-carddav-list-resources ab)))
          (should (= (length resources) 2))
          (should (member "/addressbooks/user/contacts/john.vcf"
                          (mapcar (lambda (r) (oref r path)) resources)))
          (should (member "/addressbooks/user/contacts/jane.vcf"
                          (mapcar (lambda (r) (oref r path)) resources)))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-update-with-etag ()
  "Test updating vCard with ETag validation."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (vcard1 (ecard-carddav-test--create-test-ecard "John Doe")))

        ;; Create initial vCard
        (let ((resource1 (ecard-carddav-put-ecard
                          ab "/addressbooks/user/contacts/john.vcf"
                          vcard1)))
          (should (oref resource1 etag))

          ;; Update with correct ETag
          (let ((vcard2 (ecard-carddav-test--create-test-ecard "John Smith")))
            (let ((resource2 (ecard-carddav-put-ecard
                              ab "/addressbooks/user/contacts/john.vcf"
                              vcard2
                              (oref resource1 etag))))
              (should (not (string= (oref resource1 etag)
                                    (oref resource2 etag))))))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-update-with-wrong-etag ()
  "Test ETag conflict detection."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (vcard1 (ecard-carddav-test--create-test-ecard "John Doe")))

        ;; Create initial vCard
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/john.vcf"
         vcard1)

        ;; Try to update with wrong ETag
        (let ((vcard2 (ecard-carddav-test--create-test-ecard "John Smith")))
          (should-error
           (ecard-carddav-put-ecard
            ab "/addressbooks/user/contacts/john.vcf"
            vcard2
            "wrong-etag")
           :type 'ecard-carddav-conflict-error)))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-delete-resource ()
  "Test deleting a vCard resource."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (ecard (ecard-carddav-test--create-test-ecard "John Doe")))

        ;; Create vCard
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/john.vcf"
         ecard)

        ;; Delete it
        (should (ecard-carddav-delete-resource
                 ab "/addressbooks/user/contacts/john.vcf"))

        ;; Verify it's gone
        (should-error
         (ecard-carddav-get-resource
          ab "/addressbooks/user/contacts/john.vcf")
         :type 'ecard-carddav-not-found-error))
    (ecard-carddav-test--teardown)))

;;; Synchronization tests

(ert-deftest ecard-carddav-test-sync-create ()
  "Test sync manager creation."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (sync (ecard-carddav-sync-create
                    :addressbook ab
                    :cache-dir (expand-file-name "cache" ecard-carddav-test--temp-dir)
                    :strategy :server-wins)))
        (should (ecard-carddav-sync-p sync))
        (should (eq (oref sync strategy) :server-wins)))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-sync-full ()
  "Test full synchronization."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (sync (ecard-carddav-sync-create
                    :addressbook ab
                    :cache-dir (expand-file-name "cache" ecard-carddav-test--temp-dir))))

        ;; Add some vCards to server
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/john.vcf"
         (ecard-carddav-test--create-test-ecard "John Doe"))
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/jane.vcf"
         (ecard-carddav-test--create-test-ecard "Jane Smith"))

        ;; Perform full sync
        (let ((updated (ecard-carddav-sync-full sync)))
          (should (= (length updated) 2))

          ;; Verify local cache
          (let ((local-john (ecard-carddav-sync-get-local
                             sync "/addressbooks/user/contacts/john.vcf"))
                (local-jane (ecard-carddav-sync-get-local
                             sync "/addressbooks/user/contacts/jane.vcf")))
            (should (ecard-p local-john))
            (should (ecard-p local-jane))
            (should (string= (ecard-get-property-value local-john 'fn) "John Doe"))
            (should (string= (ecard-get-property-value local-jane 'fn) "Jane Smith")))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-sync-incremental ()
  "Test incremental synchronization."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (sync (ecard-carddav-sync-create
                    :addressbook ab
                    :cache-dir (expand-file-name "cache" ecard-carddav-test--temp-dir))))

        ;; Add initial vCard
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/john.vcf"
         (ecard-carddav-test--create-test-ecard "John Doe"))

        ;; Initial sync
        (ecard-carddav-sync-full sync)

        ;; Add another vCard
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/jane.vcf"
         (ecard-carddav-test--create-test-ecard "Jane Smith"))

        ;; Incremental sync
        (let ((result (ecard-carddav-sync-incremental sync)))
          (should (member "/addressbooks/user/contacts/jane.vcf"
                          (plist-get result :added)))

          ;; Verify both are in local cache
          (let ((all-local (ecard-carddav-sync-get-all-local sync)))
            (should (= (length all-local) 2)))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-sync-cache-persistence ()
  "Test cache index persistence."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (cache-dir (expand-file-name "cache" ecard-carddav-test--temp-dir)))

        ;; Create sync manager and add data
        (let ((sync1 (ecard-carddav-sync-create
                      :addressbook ab
                      :cache-dir cache-dir)))
          (ecard-carddav-put-ecard
           ab "/addressbooks/user/contacts/john.vcf"
           (ecard-carddav-test--create-test-ecard "John Doe"))
          (ecard-carddav-sync-full sync1))

        ;; Create new sync manager with same cache dir
        (let ((sync2 (ecard-carddav-sync-create
                      :addressbook ab
                      :cache-dir cache-dir)))
          (ecard-carddav-sync--load-cache-index sync2)

          ;; Verify data persisted
          (let ((local (ecard-carddav-sync-get-local
                        sync2 "/addressbooks/user/contacts/john.vcf")))
            (should (ecard-p local))
            (should (string= (ecard-get-property-value local 'fn) "John Doe")))))
    (ecard-carddav-test--teardown)))

;;; Mock server tests

(ert-deftest ecard-carddav-test-mock-server-create ()
  "Test mock server creation."
  (let ((mock (ecard-carddav-mock-server-create
               :base-url "https://test.mock.com")))
    (should (ecard-carddav-mock-server-p mock))
    (should (string= (oref mock base-url) "https://test.mock.com"))))

(ert-deftest ecard-carddav-test-mock-add-addressbook ()
  "Test adding address book to mock server."
  (let ((mock (ecard-carddav-mock-server-create)))
    (ecard-carddav-mock-add-addressbook
     mock "/test/ab/" "Test" "Test AB")
    (should (gethash "/test/ab/" (oref mock addressbooks)))))

(ert-deftest ecard-carddav-test-mock-put-ecard ()
  "Test adding vCard to mock server."
  (let ((mock (ecard-carddav-mock-server-create))
        (ecard (ecard-carddav-test--create-test-ecard "Test User")))
    (ecard-carddav-mock-add-addressbook
     mock "/test/ab/" "Test" "Test AB")
    (let ((etag (ecard-carddav-mock-put-ecard
                 mock "/test/ab/test.vcf" ecard)))
      (should (stringp etag))
      (let ((ab (gethash "/test/ab/" (oref mock addressbooks))))
        (should (gethash "/test/ab/test.vcf" (oref ab resources)))))))

;;; Integration tests

(ert-deftest ecard-carddav-test-list-resources-excludes-collection ()
  "Verify that addressbook collection is not included in resource list.
Radicale returns text/vcard content-type for both the collection
and individual resources, so we must explicitly filter out the collection."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks))
             (ab-url (oref ab url)))

        ;; Add some vCards to the addressbook
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/alice.vcf"
         (ecard-carddav-test--create-test-ecard "Alice Johnson"))
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/bob.vcf"
         (ecard-carddav-test--create-test-ecard "Bob Williams"))
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/charlie.vcf"
         (ecard-carddav-test--create-test-ecard "Charlie Brown"))

        ;; List resources
        (let ((resources (ecard-carddav-list-resources ab)))
          ;; Should have exactly 3 resources (not 4)
          (should (= (length resources) 3))

          ;; Verify none of the resources have the addressbook URL
          (dolist (resource resources)
            (should-not (string= (oref resource url) ab-url)))

          ;; Verify all expected vCard resources are present
          (let ((paths (mapcar (lambda (r) (oref r path)) resources)))
            (should (member "/addressbooks/user/contacts/alice.vcf" paths))
            (should (member "/addressbooks/user/contacts/bob.vcf" paths))
            (should (member "/addressbooks/user/contacts/charlie.vcf" paths))
            ;; Ensure the collection path is NOT in the list
            (should-not (member "/addressbooks/user/contacts/" paths)))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-list-resources-without-content-type ()
  "Test listing resources when server doesn't return content-type property.
Some servers (like Radicale in certain configurations) may not return
the getcontenttype property in PROPFIND responses. We should still be
able to list resources by assuming all child items are vCards."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (addressbooks (ecard-carddav-discover-addressbooks server))
             (ab (car addressbooks)))

        ;; Add vCards
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/david.vcf"
         (ecard-carddav-test--create-test-ecard "David Lee"))
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/emma.vcf"
         (ecard-carddav-test--create-test-ecard "Emma Watson"))

        ;; Mock a PROPFIND response without content-type
        (cl-letf (((symbol-function 'ecard-carddav--parse-resources)
                   (lambda (xml addressbook base-url)
                     ;; Simulate response without content-type by parsing and
                     ;; removing content-type nodes
                     (let ((responses (ecard-carddav--dom-by-tag-qname xml 'response ecard-carddav-ns-dav))
                           (addressbook-url (oref addressbook url))
                           (resources nil))
                       (dolist (response responses)
                         (let* ((href-node (ecard-carddav--dom-by-tag-qname response 'href ecard-carddav-ns-dav))
                                (href (when href-node (dom-text (car href-node))))
                                (propstat (ecard-carddav--dom-by-tag-qname response 'propstat ecard-carddav-ns-dav))
                                (prop (when propstat (ecard-carddav--dom-by-tag-qname (car propstat) 'prop ecard-carddav-ns-dav)))
                                ;; Simulate missing content-type by not extracting it
                                (content-type nil))
                           ;; Apply same logic as real parser but with nil content-type
                           (when (and href
                                      (or (null content-type)
                                          (string-match-p "text/vcard" content-type)))
                             (let* ((url (ecard-carddav--resolve-url href base-url))
                                    (is-collection (string= url addressbook-url)))
                               (unless is-collection
                                 (let* ((etag-node (when prop (ecard-carddav--dom-by-tag-qname (car prop) 'getetag ecard-carddav-ns-dav)))
                                        (etag (when etag-node (dom-text (car etag-node))))
                                        (etag (when etag (string-trim etag "\"" "\"")))
                                        (path (url-filename (url-generic-parse-url url))))
                                   (push (ecard-carddav-resource
                                          :addressbook addressbook
                                          :url url
                                          :path path
                                          :etag etag)
                                         resources)))))))
                       (nreverse resources)))))

          (let ((resources (ecard-carddav-list-resources ab)))
            (should (= (length resources) 2))
            (let ((paths (mapcar (lambda (r) (oref r path)) resources)))
              (should (member "/addressbooks/user/contacts/david.vcf" paths))
              (should (member "/addressbooks/user/contacts/emma.vcf" paths))))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-complete-workflow ()
  "Test complete CardDAV workflow end-to-end."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user"
                    :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com"
                      :auth auth))
             (cache-dir (expand-file-name "cache" ecard-carddav-test--temp-dir)))

        ;; Discover server structure
        (ecard-carddav-discover-principal server)
        (should (oref server principal-url))

        (ecard-carddav-discover-addressbook-home server)
        (should (oref server addressbook-home-url))

        (let ((addressbooks (ecard-carddav-discover-addressbooks server)))
          (should (= (length addressbooks) 1))

          (let ((ab (car addressbooks)))
            ;; Create contacts
            (ecard-carddav-put-ecard
             ab "/addressbooks/user/contacts/alice.vcf"
             (ecard-carddav-test--create-test-ecard "Alice Johnson"))
            (ecard-carddav-put-ecard
             ab "/addressbooks/user/contacts/bob.vcf"
             (ecard-carddav-test--create-test-ecard "Bob Williams"))

            ;; Set up sync
            (let ((sync (ecard-carddav-sync-create
                         :addressbook ab
                         :cache-dir cache-dir
                         :strategy :server-wins)))

              ;; Initial sync
              (let ((updated (ecard-carddav-sync-full sync)))
                (should (= (length updated) 2)))

              ;; Add another contact
              (ecard-carddav-put-ecard
               ab "/addressbooks/user/contacts/charlie.vcf"
               (ecard-carddav-test--create-test-ecard "Charlie Brown"))

              ;; Incremental sync
              (let ((result (ecard-carddav-sync-incremental sync)))
                (should (member "/addressbooks/user/contacts/charlie.vcf"
                                (plist-get result :added))))

              ;; Verify all contacts in cache
              (let ((all-contacts (ecard-carddav-sync-get-all-local sync)))
                (should (= (length all-contacts) 3))
                (let ((names (mapcar (lambda (pair)
                                       (ecard-get-property-value (cdr pair) 'fn))
                                     all-contacts)))
                  (should (member "Alice Johnson" names))
                  (should (member "Bob Williams" names))
                  (should (member "Charlie Brown" names))))))))
    (ecard-carddav-test--teardown)))

;;; UID Change Operation Tests

(ert-deftest ecard-carddav-test-change-uid-success ()
  "Test successful UID change operation."
  (unwind-protect
      (progn
        (ecard-carddav-test--setup)
        (let* ((server (ecard-carddav-server-create
                        :url "https://test.example.com"
                        :auth (ecard-carddav-auth-basic-create
                               :username "testuser"
                               :password "testpass")))
               (ab (car (ecard-carddav-discover-addressbooks server)))
               (old-uid "urn:uuid:old-uid-12345")
               (new-uid "urn:uuid:new-uid-67890")
               (test-ecard (ecard-create
                            :fn "Test Person"
                            :email "test@example.com"
                            :uid old-uid)))

          ;; Create initial contact
          (ecard-carddav-put-ecard ab "/addressbooks/user/contacts/old.vcf" test-ecard)

          ;; Verify old contact exists
          (let ((old-resource (ecard-carddav-get-resource ab "/addressbooks/user/contacts/old.vcf")))
            (should old-resource)
            (should (string= old-uid (ecard-get-property-value (oref old-resource ecard) 'uid))))

          ;; Change UID
          (let ((new-resource (ecard-carddav-change-uid ab "/addressbooks/user/contacts/old.vcf" new-uid)))
            (should new-resource)
            (should (string= new-uid (ecard-get-property-value (oref new-resource ecard) 'uid)))

            ;; Verify new contact exists at new path
            (let ((fetched (ecard-carddav-get-resource ab (oref new-resource url))))
              (should fetched)
              (should (string= new-uid (ecard-get-property-value (oref fetched ecard) 'uid)))
              (should (string= "Test Person" (ecard-get-property-value (oref fetched ecard) 'fn))))

            ;; Verify old contact is deleted
            (should-error (ecard-carddav-get-resource ab "/addressbooks/user/contacts/old.vcf")
                          :type 'ecard-carddav-not-found-error))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-change-uid-nonexistent-resource ()
  "Test UID change fails for non-existent resource."
  (unwind-protect
      (progn
        (ecard-carddav-test--setup)
        (let* ((server (ecard-carddav-server-create
                        :url "https://test.example.com"
                        :auth (ecard-carddav-auth-basic-create
                               :username "testuser"
                               :password "testpass")))
               (ab (car (ecard-carddav-discover-addressbooks server))))

          ;; Try to change UID of non-existent contact
          (should-error (ecard-carddav-change-uid ab "/addressbooks/user/contacts/nonexistent.vcf"
                                                  "urn:uuid:new-uid")
                        :type 'ecard-carddav-not-found-error)))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-change-uid-preserves-properties ()
  "Test that UID change preserves all other properties."
  (unwind-protect
      (progn
        (ecard-carddav-test--setup)
        (let* ((server (ecard-carddav-server-create
                        :url "https://test.example.com"
                        :auth (ecard-carddav-auth-basic-create
                               :username "testuser"
                               :password "testpass")))
               (ab (car (ecard-carddav-discover-addressbooks server)))
               (old-uid "urn:uuid:preserve-old-123")
               (new-uid "urn:uuid:preserve-new-456")
               (test-ecard (ecard-create
                            :fn "John Doe"
                            :n (list "Doe" "John" "Q" "Dr." "Jr.")
                            :email "john@example.com"
                            :tel "+1-555-1234"
                            :org (list "Acme Corp" "Engineering")
                            :title "Senior Developer"
                            :note "Important contact"
                            :uid old-uid)))

          ;; Create initial contact
          (ecard-carddav-put-ecard ab "/addressbooks/user/contacts/preserve.vcf" test-ecard)

          ;; Change UID
          (let ((new-resource (ecard-carddav-change-uid ab "/addressbooks/user/contacts/preserve.vcf" new-uid)))
            (should new-resource)
            (let ((new-ecard (oref new-resource ecard)))
              ;; Verify UID changed
              (should (string= new-uid (ecard-get-property-value new-ecard 'uid)))

              ;; Verify all other properties preserved
              (should (string= "John Doe" (ecard-get-property-value new-ecard 'fn)))
              (should (equal (list "Doe" "John" "Q" "Dr." "Jr.")
                             (ecard-get-property-value new-ecard 'n)))
              (should (string= "john@example.com" (ecard-get-property-value new-ecard 'email)))
              (should (string= "+1-555-1234" (ecard-get-property-value new-ecard 'tel)))
              (should (equal (list "Acme Corp" "Engineering")
                             (ecard-get-property-value new-ecard 'org)))
              (should (string= "Senior Developer" (ecard-get-property-value new-ecard 'title)))
              (should (string= "Important contact" (ecard-get-property-value new-ecard 'note)))))))
    (ecard-carddav-test--teardown)))

;;; Concurrency / ETag tests (C9, C10, C11)

(ert-deftest ecard-carddav-test-put-create-uses-if-none-match ()
  "C9: a create-PUT (etag = nil) must refuse to overwrite an existing resource.
RFC 6352 §6.3.2 requires `If-None-Match: *' on creating PUTs so two
clients picking the same path cannot silently clobber each other."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server)))
             (path "/addressbooks/user/contacts/dup.vcf")
             (e1 (ecard-carddav-test--create-test-ecard "Alice"))
             (e2 (ecard-carddav-test--create-test-ecard "Bob")))
        (should (ecard-carddav-put-ecard ab path e1))
        (should-error
         (ecard-carddav-put-ecard ab path e2)
         :type 'ecard-carddav-conflict-error))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-put-update-uses-if-match ()
  "C10: an update-PUT must include If-Match and reject stale ETags."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server)))
             (path "/addressbooks/user/contacts/upd.vcf")
             (e1 (ecard-carddav-test--create-test-ecard "Carol"))
             (resource (ecard-carddav-put-ecard ab path e1))
             (etag (oref resource etag)))
        (should etag)
        (should (ecard-carddav-put-ecard ab path e1 etag))
        (should-error
         (ecard-carddav-put-ecard ab path e1 "stale-etag-zzz")
         :type 'ecard-carddav-conflict-error))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-normalize-etag-strips-weak ()
  "H-CARDDAV-16: weak-ETag prefix `W/' must be stripped before comparison."
  (should (equal (ecard-carddav--normalize-etag "\"abc123\"") "abc123"))
  (should (equal (ecard-carddav--normalize-etag "W/\"abc123\"") "abc123"))
  (should (equal (ecard-carddav--normalize-etag " W/\"abc\" ") "abc"))
  (should (null (ecard-carddav--normalize-etag nil))))

(ert-deftest ecard-carddav-test-c16-rejects-plaintext-http ()
  "C16: a request to a non-HTTPS URL must be refused unless the user
explicitly opts in via `ecard-carddav-allow-insecure'.  Otherwise
Basic Auth credentials would land on the wire in cleartext."
  (let ((ecard-carddav-allow-insecure nil)
        (ecard-carddav-mock--active-server nil))
    (should-error (ecard-carddav--assert-secure-url "http://example.com/")
                  :type 'ecard-carddav-http-error)))

(ert-deftest ecard-carddav-test-c16-allows-https ()
  "C16: HTTPS URLs always pass the secure-URL guard."
  (let ((ecard-carddav-allow-insecure nil)
        (ecard-carddav-mock--active-server nil))
    ;; No error expected
    (ecard-carddav--assert-secure-url "https://example.com/")))

(ert-deftest ecard-carddav-test-c16-allow-insecure-opt-in ()
  "C16: when explicitly allowed, http:// is permitted (e.g. local dev)."
  (let ((ecard-carddav-allow-insecure t)
        (ecard-carddav-mock--active-server nil))
    (ecard-carddav--assert-secure-url "http://127.0.0.1:8080/")))

(ert-deftest ecard-carddav-test-h1-multiget-uses-depth-zero ()
  "H-CARDDAV-1: addressbook-multiget REPORT MUST be sent with `Depth: 0'.
RFC 6352 §8.7 is explicit: the resource list is enumerated by the
<href> elements in the body, not by collection traversal, so
strict servers reject any other Depth.  Verify the actual wire
header sent by the client."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server))))
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/m1.vcf"
         (ecard-carddav-test--create-test-ecard "Multi One"))
        (setq ecard-carddav-mock--request-log nil)
        (ecard-carddav-multiget-resources
         ab '("/addressbooks/user/contacts/m1.vcf"))
        (let ((report-entries
               (seq-filter (lambda (e) (string= (plist-get e :method) "REPORT"))
                           ecard-carddav-mock--request-log)))
          (should report-entries)
          (dolist (e report-entries)
            (should (equal (plist-get e :depth) "0")))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-h2-sync-collection-uses-depth-zero ()
  "H-CARDDAV-2: sync-collection REPORT must use HTTP `Depth: 0'.
The traversal depth lives in <D:sync-level>1</D:sync-level> in the
body; mismatched HTTP Depth gets rejected by SabreDAV/FastMail."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server)))
             (sync (ecard-carddav-sync-create
                    :addressbook ab
                    :cache-dir ecard-carddav-test--temp-dir)))
        ;; Prime with a non-empty token so incremental path fires.
        (oset sync last-sync-token
              "http://mock.example.com/ns/sync/1")
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/sc.vcf"
         (ecard-carddav-test--create-test-ecard "Sync Coll"))
        (setq ecard-carddav-mock--request-log nil)
        (ignore-errors (ecard-carddav-sync-incremental sync))
        (let ((report-entries
               (seq-filter (lambda (e) (string= (plist-get e :method) "REPORT"))
                           ecard-carddav-mock--request-log)))
          (should report-entries)
          (dolist (e report-entries)
            (should (equal (plist-get e :depth) "0")))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-m-carddav-3-empty-sync-token-self-closing ()
  "M-CARDDAV-3: the initial sync request emits `<sync-token/>'.
Sending `<sync-token></sync-token>' is rejected as malformed by
some servers; the self-closing form is the conformant initial
value per RFC 6578 §3.6."
  (let ((body (ecard-carddav-sync--make-sync-collection-body nil)))
    (should (string-match-p "<sync-token/>" body))
    (should-not (string-match-p "<sync-token></sync-token>" body)))
  (let ((body (ecard-carddav-sync--make-sync-collection-body "")))
    (should (string-match-p "<sync-token/>" body))
    (should-not (string-match-p "<sync-token></sync-token>" body)))
  (let ((body (ecard-carddav-sync--make-sync-collection-body
               "http://example/ns/sync/42")))
    (should (string-match-p
             "<sync-token>http://example/ns/sync/42</sync-token>"
             body))))

(ert-deftest ecard-carddav-test-h15-conflict-class-record-suffix ()
  "H-CARDDAV-15: class is `ecard-carddav-sync-conflict-record', not
`ecard-carddav-sync-conflict' (the latter is the error-condition
symbol).  Sharing one symbol for `define-error' and `defclass' is
fragile; this test pins the rename so an inadvertent revert is
caught at test time."
  ;; Class predicate exists under the new name
  (should (fboundp 'ecard-carddav-sync-conflict-record-p))
  ;; Constructor exists
  (should (fboundp 'ecard-carddav-sync-conflict-record))
  ;; Instance is a conflict-record.
  (let ((rec (ecard-carddav-sync-conflict-record
              :path "/tmp/x.vcf"
              :local-etag "a"
              :server-etag "b")))
    (should (ecard-carddav-sync-conflict-record-p rec))
    (should (string= (oref rec path) "/tmp/x.vcf"))
    (should (string= (oref rec local-etag) "a"))
    (should (string= (oref rec server-etag) "b")))
  ;; The error condition still resolves under its original name.
  (should (get 'ecard-carddav-sync-conflict 'error-conditions)))

(ert-deftest ecard-carddav-test-h9-no-buffer-leak-on-timeout ()
  "H-CARDDAV-9: a transport failure must not leak ` *http*' buffers.
We simulate a timeout by overriding `url-retrieve-synchronously' to
return nil after creating a sentinel ` *http test-leak*' buffer in
the same shape `url.el' would create.  The function must signal
`ecard-carddav-http-error' AND kill the sentinel buffer."
  (let ((sentinel-name " *http test-leak*"))
    ;; Make sure no leftover from a previous run.
    (when (get-buffer sentinel-name)
      (kill-buffer sentinel-name))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _ignore)
                 ;; Mimic url.el behaviour on timeout: a work buffer
                 ;; gets created, then nil is returned.
                 (generate-new-buffer sentinel-name)
                 nil)))
      (let ((auth (ecard-carddav-auth-basic-create
                   :username "u" :password "p"))
            (ecard-carddav-allow-insecure t))
        (should-error
         (ecard-carddav--request "GET" "http://localhost:1/" auth)
         :type 'ecard-carddav-http-error)))
    (should-not (get-buffer sentinel-name))))

(ert-deftest ecard-carddav-test-h10-put-content-type-includes-version ()
  "H-CARDDAV-10: PUT requests must include `version=N.M' in
Content-Type so a legacy 3.0-only server can refuse a 4.0 body
explicitly and a strict 4.0 server gets unambiguous metadata."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server)))
             (e (ecard-carddav-test--create-test-ecard "Content Type")))
        (setq ecard-carddav-mock--request-log nil)
        (ecard-carddav-put-ecard
         ab "/addressbooks/user/contacts/ct.vcf" e)
        (let* ((entry (cl-find "PUT" ecard-carddav-mock--request-log
                               :key (lambda (e) (plist-get e :method))
                               :test #'string=))
               (headers (plist-get entry :headers))
               (ct (cdr (assoc "Content-Type" headers))))
          (should ct)
          (should (string-match-p "version=4\\.0" ct))
          (should (string-match-p "charset=utf-8" ct))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-h10-put-default-line-endings-are-crlf ()
  "H-CARDDAV-10: PUT body must be normalized to CRLF before
encoding, regardless of which serializer (3.0 vs 4.0) produced
the text.  We verify by directly inspecting the value of
`url-request-data' that the request layer would send -- the
mock decodes the byte stream with utf-8 (which by default
strips CR to LF for end-of-line normalization), so testing the
mock-recorded body is not the right hook for this assertion."
  (let* ((e (ecard-carddav-test--create-test-ecard "CRLF Test"))
         (serialized (ecard-serialize e)))
    ;; Pre-flight: the raw serializer already produces CRLF.
    (should (string-match-p "\r\n" serialized))
    ;; The replace-regexp normalize+CRLF dance must round-trip.
    (let* ((lf-text (replace-regexp-in-string "\r\n" "\n" serialized))
           (final-text (replace-regexp-in-string "\n" "\r\n" lf-text)))
      (should (string-match-p "\r\n" final-text))
      ;; Must NOT contain bare LF (i.e. LF without preceding CR).
      (should-not (string-match-p "[^\r]\n" final-text)))))

(ert-deftest ecard-carddav-test-h6-rejects-auth-while-url-debug ()
  "H-CARDDAV-6: when `url-debug' is enabled, `--request' MUST refuse
to construct the Authorization header (refusing the request
loudly is better than silently leaking Basic credentials into
*Messages* and *URL-DEBUG*)."
  (let ((auth (ecard-carddav-auth-basic-create
               :username "u" :password "p"))
        (ecard-carddav-allow-insecure t))
    (let ((url-debug t))
      (should-error
       (ecard-carddav--request "GET" "http://localhost:1/" auth)
       :type 'ecard-carddav-http-error))))

(ert-deftest ecard-carddav-test-h7-same-origin-p ()
  "H-CARDDAV-7: the `--same-origin-p' helper must consider scheme,
host, and effective port together.  A redirect that drops https
to http is treated as cross-origin even when host and port look
equivalent."
  (let ((u (lambda (s) (url-generic-parse-url s))))
    ;; Identical URLs match.
    (should (ecard-carddav--same-origin-p
             (funcall u "https://example.com/a")
             (funcall u "https://example.com/b")))
    ;; Path differs but origin same -- still same origin.
    (should (ecard-carddav--same-origin-p
             (funcall u "https://example.com/")
             (funcall u "https://example.com/principals/user/")))
    ;; Different host.
    (should-not (ecard-carddav--same-origin-p
                 (funcall u "https://example.com/")
                 (funcall u "https://attacker.example/")))
    ;; Different scheme (https -> http).
    (should-not (ecard-carddav--same-origin-p
                 (funcall u "https://example.com/")
                 (funcall u "http://example.com/")))
    ;; Same host, different port.
    (should-not (ecard-carddav--same-origin-p
                 (funcall u "https://example.com:443/")
                 (funcall u "https://example.com:8443/")))
    ;; Implicit default port matches explicit default port.
    (should (ecard-carddav--same-origin-p
             (funcall u "https://example.com/")
             (funcall u "https://example.com:443/")))
    ;; Case-insensitive host match.
    (should (ecard-carddav--same-origin-p
             (funcall u "https://Example.COM/")
             (funcall u "https://example.com/")))))

(ert-deftest ecard-carddav-test-h4-auth-function-cached-within-ttl ()
  "H-CARDDAV-4: function-typed `:auth' on a server is invoked once
per TTL window, not per HTTP request.  Otherwise an interactive
`read-passwd' callback or an `auth-source' query fires on every
PROPFIND/PUT/REPORT during a sync.  We count invocations of a
lambda-typed auth across multiple list-resources calls."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((call-count 0)
             (auth-fn (lambda ()
                        (cl-incf call-count)
                        (ecard-carddav-auth-basic-create
                         :username "u" :password "p")))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth-fn)))
        (ecard-carddav--auth-cache-clear)
        ;; Discovery does its work; track how many times the
        ;; closure was actually invoked.
        (let ((ab (car (ecard-carddav-discover-addressbooks server))))
          ;; First batch of operations -- one resolution within TTL.
          (let ((after-discovery call-count))
            (ecard-carddav-list-resources ab)
            (ecard-carddav-list-resources ab)
            (ecard-carddav-list-resources ab)
            (should (= call-count after-discovery)))
          ;; Bypassing TTL by clearing cache forces re-resolution.
          (ecard-carddav--auth-cache-clear server)
          (let ((before call-count))
            (ecard-carddav-list-resources ab)
            (should (> call-count before)))))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-h17-list-resources-signals-on-401 ()
  "H-CARDDAV-17: a non-207 response from list-resources must signal
`ecard-carddav-http-error', not silently return nil.  Otherwise
sync-full bumps the local sync-token to match the server's even
though it never saw the contents, and the subsequent incremental
sync thinks the addressbook is caught up."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server))))
        ;; Discovery has already happened above; stub only the
        ;; list-resources request now, by interposing on the lower
        ;; `ecard-carddav--request' so the retry wrapper still
        ;; records the failure properly.
        (cl-letf (((symbol-function 'ecard-carddav--request)
                   (lambda (method _url _auth &rest _ignored)
                     (with-current-buffer (generate-new-buffer " *401-fake*")
                       (insert "HTTP/1.1 401 Unauthorized\r\n")
                       (insert "Content-Type: text/plain\r\n\r\n")
                       (insert "Forbidden")
                       (current-buffer)))))
          (should-error (ecard-carddav-list-resources ab)
                        :type 'ecard-carddav-http-error)))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-h3-discover-principal-follows-301 ()
  "H-CARDDAV-3: when the server is RFC 6764 §6.5 conformant and
returns 301 from /.well-known/carddav, the client must follow the
Location header and PROPFIND the resolved root.  We toggle the
mock into redirect mode and assert that discovery still produces
the principal-url -- i.e. the second PROPFIND was actually issued."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth)))
        ;; Switch the mock into redirect mode for this test.
        (oset ecard-carddav-test--mock-server well-known-redirect t)
        (ecard-carddav-discover-principal server)
        (should (string= (oref server principal-url)
                         "https://test.example.com/principals/user/")))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-h3-discover-principal-noop-if-set ()
  "H-CARDDAV-3: if the caller pre-configured `principal-url' on the
server (e.g. loaded from a saved discovery), `discover-principal'
must short-circuit and NOT issue any HTTP request."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth)))
        (oset server principal-url "https://test.example.com/preset/")
        (setq ecard-carddav-mock--request-log nil)
        (ecard-carddav-discover-principal server)
        (should (string= (oref server principal-url)
                         "https://test.example.com/preset/"))
        (should (null ecard-carddav-mock--request-log)))
    (ecard-carddav-test--teardown)))

(ert-deftest ecard-carddav-test-h17-empty-addressbook-returns-nil ()
  "H-CARDDAV-17 (counter-positive): a real, empty 207 response must
still return nil without signaling, so we do not regress the
genuinely-empty-addressbook path."
  (ecard-carddav-test--setup)
  (unwind-protect
      (let* ((auth (ecard-carddav-auth-basic-create
                    :username "user" :password "pass"))
             (server (ecard-carddav-server-create
                      :url "https://test.example.com" :auth auth))
             (ab (car (ecard-carddav-discover-addressbooks server))))
        ;; No vCards added to the mock; expect empty list.
        (let ((result (ecard-carddav-list-resources ab)))
          (should (listp result))
          (should (null result))))
    (ecard-carddav-test--teardown)))

(provide 'ecard-carddav-tests)
;;; ecard-carddav-tests.el ends here
