;;; org-canvas-core-delete-test.el --- Tests for org-canvas-core-delete -*- lexical-binding: t; -*-

;;; Commentary:

;; Specs for `org-canvas-core-delete'.

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)
(require 'org-canvas-pages)
(require 'org-canvas-announcements)
(require 'org-canvas-discussions)
(require 'org-canvas-assignments)
(require 'org-canvas-rubrics)
(require 'org-canvas-files)
(require 'org-canvas)

(describe "org-canvas--delete-all-items (mocked)"
  (it "deletes items from Canvas via queued helper"
    (with-org-canvas-test-config
      (let ((queued-args nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional _params)
                     '(((id . 1) (title . "Item 1"))
                       ((id . 2) (title . "Item 2")))))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (items options)
                     (setq queued-args
                           (list items
                                 (org-canvas--delete-all-options-url-fn options)
                                 (org-canvas--delete-all-options-id-field options)
                                 (org-canvas--delete-all-options-title-field options)
                                 (org-canvas--delete-all-options-skip-fn options)))
                     (cons 2 '("1" "2")))))
		 (let ((deleted (org-canvas--delete-all-items (list :feature "items"
								    :endpoint "items"
								    :file nil))))
            (expect deleted :to-equal 2)
            ;; Verify queued helper received correct args
            (expect (length (nth 0 queued-args)) :to-equal 2)
            (expect (nth 2 queued-args) :to-equal 'id)
            (expect (nth 3 queued-args) :to-equal 'title))))))

  (it "passes skip-fn to queued helper"
    (with-org-canvas-test-config
      (let ((queued-skip-fn nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional _params)
                     '(((id . 1) (title . "Keep") (front_page . t))
                       ((id . 2) (title . "Delete") (front_page . :json-false)))))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (_items options)
                     (setq queued-skip-fn
                           (org-canvas--delete-all-options-skip-fn options))
                     (cons 1 '("2")))))
		 (org-canvas--delete-all-items (list :feature "pages"
						     :endpoint "pages"
						     :file nil
						     :skip-fn (lambda (item) (eq (alist-get 'front_page item) t))))
          (expect queued-skip-fn :not :to-be nil)))))

  (it "uses custom id-field and title-field"
    (with-org-canvas-test-config
      (let ((queued-args nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional _params)
                     '(((url . "my-page") (name . "My Page")))))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (items options)
                     (setq queued-args
                           (list items
                                 (org-canvas--delete-all-options-url-fn options)
                                 (org-canvas--delete-all-options-id-field options)
                                 (org-canvas--delete-all-options-title-field options)))
                     (cons 1 '("my-page")))))
		 (let ((deleted (org-canvas--delete-all-items (list :feature "pages"
								    :endpoint "pages"
								    :file nil
								    :id-field 'url
								    :title-field 'name))))
            (expect deleted :to-equal 1)
            (expect (nth 2 queued-args) :to-equal 'url)
            (expect (nth 3 queued-args) :to-equal 'name))))))

  (it "constructs correct endpoint-fn"
    (with-org-canvas-test-config
      (let ((captured-endpoint-fn nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional _params)
                     '(((id . 42) (title . "Test")))))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (_items options)
                     (setq captured-endpoint-fn
                           (org-canvas--delete-all-options-url-fn options))
                     (cons 1 '("42")))))
		 (org-canvas--delete-all-items (list :feature "items"
						     :endpoint "things"
						     :file nil))
          ;; Verify endpoint-fn produces correct URL
          (let ((url (funcall captured-endpoint-fn 42)))
            (expect url :to-match "things/42$"))))))

  (it "cleans local properties from org file"
    (let ((temp-file (make-temp-file "test-canvas" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Item 1
:PROPERTIES:
:CANVAS_ID: 1
:LAST_SYNCED: [2024-01-01 Mon]
:END:

* Item 2
:PROPERTIES:
:CANVAS_ID: 2
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 1) (title . "Item 1")))))
                        ((symbol-function 'org-canvas--delete-items-queued)
                         (lambda (_items _options)
                           (cons 1 '("1")))))
                       (org-canvas--delete-all-items (list :feature "items"
							   :endpoint "items"
							   :file temp-file))))
            ;; Check that both items' properties were cleared
            (with-current-buffer (find-file-noselect temp-file)
              (goto-char (point-min))
              (org-back-to-heading)
              (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
              ;; Item 2 is not on Canvas at all, so its stale stamp goes too
              (outline-next-heading)
              (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)))
        (delete-file temp-file)))))

(defun test-org-canvas-delete--stamps (file prop)
  "Return the (HEADING . PROP value) pairs of FILE, in order."
  (with-current-buffer (org-canvas--find-file-noselect file)
    (revert-buffer t t t)
    (org-map-entries
     (lambda () (cons (org-get-heading t t t t) (org-entry-get (point) prop)))
     nil 'file)))

(describe "org-canvas--delete-all-items clears only what it deleted (#324)"
  (it "keeps the stamps of a skipped and a failed item, clears the deleted one"
    (let ((temp-file (make-temp-file "test-canvas" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n"
                      ":PAYLOAD_HASH: aaa\n:END:\n"
                      "* Failed\n:PROPERTIES:\n:CANVAS_ID: 2\n"
                      ":PAYLOAD_HASH: bbb\n:END:\n"
                      "* Gone\n:PROPERTIES:\n:CANVAS_ID: 3\n"
                      ":PAYLOAD_HASH: ccc\n:END:\n"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((id . 1) (title . "Kept") (protect . t))
                             ((id . 2) (title . "Failed"))
                             ((id . 3) (title . "Gone")))))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_method url &rest _)
                           (when (string-match-p "items/2\\'" url)
                             (org-canvas--signal 'org-canvas-api-error "nope"))
                           nil))
                        ((symbol-function 'message) #'ignore))
                (expect (org-canvas--delete-all-items
                         (list :feature "items" :endpoint "items"
                               :file temp-file
                               :skip-fn (lambda (item) (alist-get 'protect item))
                               :skip-reason "protected"))
                        :to-equal 1)))
            (expect (test-org-canvas-delete--stamps temp-file "CANVAS_ID")
                    :to-equal '(("Kept" . "1") ("Failed" . "2") ("Gone" . nil)))
            (expect (test-org-canvas-delete--stamps temp-file "PAYLOAD_HASH")
                    :to-equal '(("Kept" . "aaa") ("Failed" . "bbb")
                                ("Gone" . nil))))
        (when (get-file-buffer temp-file)
          (with-current-buffer (get-file-buffer temp-file)
            (set-buffer-modified-p nil)
            (kill-buffer)))
        (delete-file temp-file))))

  (it "keeps the front page's CANVAS_URL"
    (let ((temp-file (make-temp-file "test-canvas" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Home\n:PROPERTIES:\n:CANVAS_URL: home\n:END:\n"
                      "* Syllabus\n:PROPERTIES:\n:CANVAS_URL: syllabus\n:END:\n"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((url . "home") (title . "Home") (front_page . t))
                             ((url . "syllabus") (title . "Syllabus")
                              (front_page . :json-false)))))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) nil))
                        ((symbol-function 'message) #'ignore))
                (org-canvas--delete-all-items
                 (list :feature "pages" :endpoint "pages" :file temp-file
                       :id-field 'url :id-property "CANVAS_URL"
                       :skip-fn (lambda (item) (eq (alist-get 'front_page item) t))
                       :skip-reason "front page"))))
            (expect (test-org-canvas-delete--stamps temp-file "CANVAS_URL")
                    :to-equal '(("Home" . "home") ("Syllabus" . nil))))
        (when (get-file-buffer temp-file)
          (with-current-buffer (get-file-buffer temp-file)
            (set-buffer-modified-p nil)
            (kill-buffer)))
        (delete-file temp-file)))))

(describe "org-canvas--clean-local-sync-properties keeps what Canvas still has (#324)"
  (it "keeps a kept heading's children and clears a deleted heading's"
    (let ((temp-file (make-temp-file "test-canvas" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Failed quiz\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                      "** Q1\n:PROPERTIES:\n:CANVAS_ID: 11\n:END:\n"
                      "* Deleted quiz\n:PROPERTIES:\n:CANVAS_ID: 2\n:END:\n"
                      "** Q2\n:PROPERTIES:\n:CANVAS_ID: 22\n:END:\n"))
            (with-org-canvas-test-config
              (org-canvas--clean-local-sync-properties temp-file '("1")))
            (expect (test-org-canvas-delete--stamps temp-file "CANVAS_ID")
                    :to-equal '(("Failed quiz" . "1") ("Q1" . "11")
                                ("Deleted quiz" . nil) ("Q2" . nil))))
        (when (get-file-buffer temp-file)
          (with-current-buffer (get-file-buffer temp-file)
            (set-buffer-modified-p nil)
            (kill-buffer)))
        (delete-file temp-file))))

  (it "names kept ids by alist key or function, normalized"
    (let ((items [((id . 1)) ((id . 2)) ((id . "three")) ((name . "no id"))]))
      (expect (org-canvas--delete-kept-ids items 'id '("2"))
              :to-equal '("1" "three"))
      (expect (org-canvas--delete-kept-ids
               items (lambda (item) (alist-get 'id item)) nil)
              :to-equal '("1" "2" "three")))))

(describe "org-canvas--delete-items-queued"
  (it "returns (0 . nil) for empty items list"
    (let ((result (org-canvas--delete-items-queued nil
                                                   (org-canvas--delete-all-options
                                                    :url-fn (lambda (id) (format "http://example.com/%s" id))))))
      (expect (car result) :to-equal 0)
      (expect (cdr result) :to-be nil)))

  (it "returns (0 . nil) when all items are skipped"
    (let ((result (org-canvas--delete-items-queued '(((id . 1) (title . "A")) ((id . 2) (title . "B")))
                                                   (org-canvas--delete-all-options
                                                    :url-fn (lambda (id) (format "http://example.com/%s" id))
                                                    :skip-fn (lambda (_item) t)))))
      (expect (car result) :to-equal 0)
      (expect (cdr result) :to-be nil)))

  (it "deletes items and collects results"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args) nil)))
        (let ((result (org-canvas--delete-items-queued '(((id . 1) (title . "First"))
                                                         ((id . 2) (title . "Second")))
                                                       (org-canvas--delete-all-options
                                                        :url-fn (lambda (id) (format "http://example.com/%s" id))))))
          (expect (car result) :to-equal 2)
          (expect (member "1" (cdr result)) :to-be-truthy)
          (expect (member "2" (cdr result)) :to-be-truthy)))))

  (it "continues on error and only counts successes"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     (setq call-count (1+ call-count))
                     (when (= call-count 1)
                       (error "Delete failed")))))
          (let ((result (org-canvas--delete-items-queued '(((id . 1) (title . "Fail"))
                                                           ((id . 2) (title . "Succeed")))
                                                         (org-canvas--delete-all-options
                                                          :url-fn (lambda (id) (format "http://example.com/%s" id))))))
            (expect (car result) :to-equal 1)
            (expect (cdr result) :to-equal '("2")))))))

  (it "redacts a credential in the failed-delete message"
    (with-org-canvas-test-config
      (let ((said nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _)
                     (error "Delete failed canvas_session=HIJACKME")))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) said))))
          (org-canvas--delete-items-queued
           '(((id . 1) (title . "Fail")))
           (org-canvas--delete-all-options
            :url-fn (lambda (id) (format "http://example.com/%s" id)))))
        (expect (cl-some (lambda (m) (string-match-p "Delete failed" m)) said)
                :to-be-truthy)
        (expect (cl-some (lambda (m) (string-match-p "MASKED" m)) said)
                :to-be-truthy)
        (expect (cl-some (lambda (m) (string-match-p "HIJACKME" m)) said)
                :to-be nil))))

  (it "converts numeric IDs to strings in deleted-ids"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args) nil)))
        (let ((result (org-canvas--delete-items-queued '(((id . 42) (title . "Numeric")))
                                                       (org-canvas--delete-all-options
                                                        :url-fn (lambda (id) (format "http://example.com/%s" id))))))
          (expect (car result) :to-equal 1)
          (expect (car (cdr result)) :to-equal "42")))))

  (it "keeps string IDs as-is in deleted-ids"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args) nil)))
        (let ((result (org-canvas--delete-items-queued '(((id . "my-page") (title . "String")))
                                                       (org-canvas--delete-all-options
                                                        :url-fn (lambda (id) (format "http://example.com/%s" id))))))
          (expect (car result) :to-equal 1)
          (expect (car (cdr result)) :to-equal "my-page")))))

  (it "passes correct URL from endpoint-fn"
    (with-org-canvas-test-config
      (let ((captured-url nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest _args)
                     (setq captured-url url)
                     nil)))
          (org-canvas--delete-items-queued '(((id . 5) (title . "Test")))
                                           (org-canvas--delete-all-options
                                            :url-fn (lambda (id) (format "http://canvas.example.com/items/%s" id))))
          (expect captured-url :to-equal "http://canvas.example.com/items/5")))))

  (it "skips items with skip-fn and deletes the rest"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args) nil)))
        (let ((result (org-canvas--delete-items-queued '(((id . 1) (title . "Keep") (front_page . t))
                                                         ((id . 2) (title . "Delete") (front_page . :json-false)))
                                                       (org-canvas--delete-all-options
                                                        :url-fn (lambda (id) (format "http://example.com/%s" id))
                                                        :skip-fn (lambda (item) (eq (alist-get 'front_page item) t))))))
          (expect (car result) :to-equal 1))))))

(describe "org-canvas--delete-item-at-point (mocked)"
  (it "deletes item and clears properties"
    (with-test-api
      (with-temp-org-buffer
       "* Test Item
:PROPERTIES:
:CANVAS_ID: 555
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (org-canvas--delete-item-at-point "item"
                                           (org-canvas--delete-at-point-options :endpoint "items/%s"))
         (expect-api-called 'DELETE "items/555")
         (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
         (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

  (it "clears the id stamps of every heading below the deleted one (#331)"
    (with-test-api
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:CANVAS_ID: 555
:END:
** Item
:PROPERTIES:
:CANVAS_ITEM_ID: item-1
:LAST_SYNCED: [2024-01-01 Mon]
:END:
*** Criterion
:PROPERTIES:
:CANVAS_CRITERION_ID: _1
:END:
* Next
:PROPERTIES:
:CANVAS_ID: 556
:END:
"
       (goto-char (point-min))
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (org-canvas--delete-item-at-point "item"
                                           (org-canvas--delete-at-point-options :endpoint "items/%s")))
       (expect (org-map-entries
                (lambda ()
                  (list (org-entry-get (point) "CANVAS_ID")
                        (org-entry-get (point) "CANVAS_ITEM_ID")
                        (org-entry-get (point) "LAST_SYNCED")
                        (org-entry-get (point) "CANVAS_CRITERION_ID")))
                nil 'file)
               :to-equal '((nil nil nil nil) (nil nil nil nil)
                           (nil nil nil nil) ("556" nil nil nil))))))

  (it "errors when no CANVAS_ID present"
    (with-temp-org-buffer
     "* New Item
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (expect (org-canvas--delete-item-at-point "item"
                                               (org-canvas--delete-at-point-options :endpoint "items/%s"))
             :to-throw 'user-error)))

  (it "uses custom id-property"
    (with-test-api
      (with-temp-org-buffer
       "* My Page
:PROPERTIES:
:CANVAS_URL: my-page-slug
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (org-canvas--delete-item-at-point "page"
                                           (org-canvas--delete-at-point-options :endpoint "pages/%s"
                                                                                :id-property "CANVAS_URL"))
         (expect-api-called 'DELETE "pages/my-page-slug"))))))

(describe "org-canvas--delete-all-items edge cases (mocked)"
  (it "passes list-params to GET request"
    (with-org-canvas-test-config
      (let ((captured-params nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional params)
                     (setq captured-params params)
                     nil))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (_items _options)
                     (cons 0 nil))))
		 (org-canvas--delete-all-items (list :feature "items"
						     :endpoint "items"
						     :file nil
						     :list-params '(("filter" . "active"))))
          (expect captured-params :to-equal '(("filter" . "active")))))))

  (it "returns 0 for empty remote items"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method _url &optional _params) nil))
                ((symbol-function 'org-canvas--delete-items-queued)
                 (lambda (_items _options)
                   (cons 0 nil))))
               (let ((deleted (org-canvas--delete-all-items (list :feature "items"
								  :endpoint "items"
								  :file nil))))
          (expect deleted :to-equal 0)))))

  (it "does not clean properties when file is nil"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method _url &optional _params)
                   '(((id . 1) (title . "Item")))))
                ((symbol-function 'org-canvas--delete-items-queued)
                 (lambda (_items _options)
                   (cons 1 '("1")))))
               (let ((deleted (org-canvas--delete-all-items (list :feature "items"
								  :endpoint "items"
								  :file nil))))
          (expect deleted :to-equal 1))))))

;;;; Delete-all snapshots (issue #555)

(describe "org-canvas--delete-all-items writes a snapshot (issue #555)"
  (it "writes one JSON file of what is about to go, before the first DELETE"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((deleted-before-snapshot nil))
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_method _url &optional _params)
                       ;; One item Org syncs and one no heading claims: the
                       ;; Canvas-only half is the snapshot's value.
                       '(((id . 1) (title . "Synced"))
                         ((id . 2) (title . "Canvas-only")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest _args)
                       ;; A DELETE that fired with no snapshot on disk yet.
                       (when (and (eq method 'DELETE)
                                  (null (test-org-canvas-delete--snapshot-files
                                         snapshot-dir)))
                         (setq deleted-before-snapshot t))
                       nil)))
            (org-canvas--delete-all-items
             (list :feature "pages" :endpoint "pages" :file nil))
            (expect deleted-before-snapshot :to-be nil)
            (let ((files (test-org-canvas-delete--snapshot-files snapshot-dir)))
              (expect (length files) :to-equal 1)
              (expect (file-name-nondirectory (car files))
                      :to-match "-pages-all\\.json\\'")
              ;; What went is in it, Canvas-only material included.
              (expect (test-org-canvas-delete--snapshot-titles (car files))
                      :to-contain "Canvas-only")))))))

  (it "keeps what skip-fn protects out of the snapshot"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional _params)
                     '(((id . 1) (title . "Front Page") (front_page . t))
                       ((id . 2) (title . "Plain Page")))))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (&rest _) (cons 1 nil))))
          (org-canvas--delete-all-items
           (list :feature "pages" :endpoint "pages" :file nil
                 :skip-fn (lambda (item) (eq (alist-get 'front_page item) t))))
          (let ((files (test-org-canvas-delete--snapshot-files snapshot-dir)))
            (expect (length files) :to-equal 1)
            (expect (test-org-canvas-delete--snapshot-titles (car files))
                    :to-equal '("Plain Page")))))))

  (it "writes nothing for an empty listing"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional _params) nil))
                  ((symbol-function 'org-canvas--delete-items-queued)
                   (lambda (&rest _) (cons 0 nil))))
          (org-canvas--delete-all-items
           (list :feature "pages" :endpoint "pages" :file nil))
          (expect (test-org-canvas-delete--snapshot-files snapshot-dir)
                  :to-be nil)))))

  (it "writes nothing on a course marked read-only"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((org-canvas-read-only t))
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_method _url &optional _params)
                       '(((id . 1) (title . "Item")))))
                    ((symbol-function 'org-canvas--delete-items-queued)
                     (lambda (&rest _) (cons 1 nil))))
            (org-canvas--delete-all-items
             (list :feature "pages" :endpoint "pages" :file nil))))
        (expect (test-org-canvas-delete--snapshot-files snapshot-dir)
                :to-be nil)))))

(describe "org-canvas--delete-all-runtime names the snapshot (issue #555)"
  (it "says where the JSON of what went is"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((messages nil))
          (with-sync-test-env
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) messages)))
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method _url &optional _params)
                         '(((id . 1) (title . "Item")))))
                      ((symbol-function 'org-canvas--delete-items-queued)
                       (lambda (&rest _) (cons 1 '("1")))))
              (org-canvas--delete-all-runtime
               (list :feature "pages" :endpoint "pages" :file nil))))
          (expect (car messages)
                  :to-match "Pages deletion complete\\. 1 removed; its JSON is in .+-pages-all\\.json")))))

  (it "says nothing of a snapshot when nothing was listed"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((messages nil))
          (with-sync-test-env
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) messages)))
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method _url &optional _params) nil))
                      ((symbol-function 'org-canvas--delete-items-queued)
                       (lambda (&rest _) (cons 0 nil))))
              (org-canvas--delete-all-runtime
               (list :feature "pages" :endpoint "pages" :file nil))))
          (expect (car messages)
                  :to-equal "Pages deletion complete. 0 removed."))))))

(describe "org-canvas--delete-item-at-point edge cases (mocked)"
  (it "handles delete failure gracefully"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Cannot delete"))))
                ((symbol-function 'y-or-n-p) (lambda (_) t)))
        (with-temp-org-buffer
         "* Item to Delete
:PROPERTIES:
:CANVAS_ID: 123
:END:
"
         (org-back-to-heading)
         ;; Should return nil on failure, not throw
         (let ((result (org-canvas--delete-item-at-point "item"
                                                         (org-canvas--delete-at-point-options :endpoint "items/%s"))))
           (expect result :to-be nil))))))

  (it "returns declined when user cancels"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (with-temp-org-buffer
         "* Item
:PROPERTIES:
:CANVAS_ID: 456
:END:
"
         (org-back-to-heading)
         ;; Declined, which is not a failure (#525)
         (let ((result (org-canvas--delete-item-at-point "item"
                                                         (org-canvas--delete-at-point-options :endpoint "items/%s"))))
           (expect result :to-be 'declined)))))))

(describe "org-canvas--delete-all-items edge paths"
  (it "handles empty remote items list"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method _url &optional _params) nil))
                ((symbol-function 'org-canvas--delete-items-queued)
                 (lambda (_items _options)
                   (cons 0 nil))))
               (let ((deleted (org-canvas--delete-all-items (list :feature "items"
								  :endpoint "items"
								  :file nil))))
          (expect deleted :to-equal 0)))))

  (it "keeps the stamp of an item whose delete failed (#324)"
    (let ((temp-file (make-temp-file "test-canvas" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Item A
:PROPERTIES:
:CANVAS_ID: 1
:LAST_SYNCED: [2024-01-01 Mon]
:END:

* Item B
:PROPERTIES:
:CANVAS_ID: 2
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 1) (title . "Item A"))
                             ((id . 2) (title . "Item B")))))
                        ((symbol-function 'org-canvas--delete-items-queued)
                         (lambda (_items _options)
                           ;; Simulate: item 1 deleted, item 2 failed
                           (cons 1 '("1")))))
                       (org-canvas--delete-all-items (list :feature "items"
							   :endpoint "items"
							   :file temp-file))))
            ;; Item A was deleted; item B is still on Canvas and keeps it
            (with-current-buffer (find-file-noselect temp-file)
              (goto-char (point-min))
              (org-back-to-heading)
              (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
              (outline-next-heading)
              (expect (org-entry-get (point) "CANVAS_ID") :to-equal "2")))
        (delete-file temp-file))))

  (it "does not clean properties when file is nil"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method _url &optional _params)
                   '(((id . 1) (title . "Item")))))
                ((symbol-function 'org-canvas--delete-items-queued)
                 (lambda (_items _options)
                   (cons 1 '("1")))))
        ;; Should not error even with nil file
               (let ((deleted (org-canvas--delete-all-items (list :feature "items"
								  :endpoint "items"
								  :file nil))))
          (expect deleted :to-equal 1))))))

(describe "org-canvas--delete-item-at-point additional tests"
  (it "preserves properties on API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Server error"))))
                ((symbol-function 'y-or-n-p) (lambda (_) t)))
        (with-temp-org-buffer
         "* Test Item
:PROPERTIES:
:CANVAS_ID: 999
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"
         (org-back-to-heading)
         (org-canvas--delete-item-at-point "item"
                                           (org-canvas--delete-at-point-options :endpoint "items/%s"))
         ;; Properties should be preserved on failure
         (expect (org-entry-get (point) "CANVAS_ID") :to-equal "999")
         (expect (org-entry-get (point) "LAST_SYNCED") :to-equal "[2024-01-01 Mon]")))))

  (it "succeeds and clears all sync properties"
    (with-test-api
      (with-temp-org-buffer
       "* Item
:PROPERTIES:
:CANVAS_ID: 555
:CANVAS_URL: my-url
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (let ((result (org-canvas--delete-item-at-point "item"
                                                         (org-canvas--delete-at-point-options :endpoint "items/%s"))))
           (expect result :to-be 'deleted)
           (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
           (expect (org-entry-get (point) "CANVAS_URL") :to-be nil)
           (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))))

(describe "org-canvas--prune-collect-local-ids"
  (it "collects ids from headings at all levels"
    (let ((temp-file (make-temp-file "prune-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* A\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n** B\n:PROPERTIES:\n:CANVAS_ID: 2\n:END:\n* C\n"))
            (expect (org-canvas--prune-collect-local-ids temp-file "CANVAS_ID")
                    :to-equal '("1" "2")))
        (let ((buf (find-buffer-visiting temp-file)))
          (when buf (kill-buffer buf)))
        (delete-file temp-file))))

  (it "signals user-error when the file is missing"
    (expect (org-canvas--prune-collect-local-ids "/nonexistent/x.org" "CANVAS_ID")
            :to-throw 'user-error)))

(describe "org-canvas--prune-runtime (mocked)"
  (it "deletes only remote items absent from the org file"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org"))
            (pruned-items nil))
        (unwind-protect
            (progn
              (with-temp-file temp-file
                (insert "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((id . 1) (title . "Kept"))
                             ((id . 2) (title . "Orphan A"))
                             ((id . 3) (title . "Orphan B")))))
                        ((symbol-function 'y-or-n-p) (lambda (_) t))
                        ((symbol-function 'org-canvas--delete-items-queued)
                         (lambda (items &rest _)
                           (setq pruned-items items)
                           (cons (length items) nil))))
                       (expect (org-canvas--prune-runtime (list :feature "pages"
								:endpoint "pages" :file temp-file))
                        :to-equal 2)
                (expect (mapcar (lambda (i) (alist-get 'id i)) pruned-items)
                        :to-equal '(2 3))))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file)))))

  (it "respects skip-fn (protected items are not orphans)"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org"))
        (pruned-items nil))
        (unwind-protect
            (progn
              (with-temp-file temp-file (insert "* Empty\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((id . 1) (title . "Front") (front_page . t))
                             ((id . 2) (title . "Orphan")))))
                        ((symbol-function 'y-or-n-p) (lambda (_) t))
                        ((symbol-function 'org-canvas--delete-items-queued)
                         (lambda (items &rest _)
                           (setq pruned-items items)
                           (cons (length items) nil))))
                       (org-canvas--prune-runtime (list :feature "pages"
							:endpoint "pages" :file temp-file
							:skip-fn (lambda (item) (eq (alist-get 'front_page item) t))))
                (expect (length pruned-items) :to-equal 1)
                (expect (alist-get 'id (car pruned-items)) :to-equal 2)))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file)))))

  (it "counts protected items in the prune tally (issue #81)"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org"))
            (logged nil))
        (unwind-protect
            (progn
              (with-temp-file temp-file (insert "* Empty\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((id . 1) (title . "Front") (front_page . t))
                             ((id . 2) (title . "Orphan")))))
                        ((symbol-function 'y-or-n-p) (lambda (_) nil))
                        ((symbol-function 'org-canvas--log-info)
                         (lambda (_l fmt &rest args)
                           (push (apply #'format fmt args) logged))))
                       (org-canvas--prune-runtime (list :feature "pages"
							:endpoint "pages" :file temp-file
							:skip-fn (lambda (item) (eq (alist-get 'front_page item) t))))
                ;; Without this the front page is simply missing from the
                ;; tally, which reads as "there was nothing else there".
                (expect (car (last logged)) :to-match ", 1 protected")))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file)))))

  (it "omits the protected count when no skip-fn applies"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org"))
            (logged nil))
        (unwind-protect
            (progn
              (with-temp-file temp-file (insert "* Empty\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) '(((id . 2) (title . "Orphan")))))
                        ((symbol-function 'y-or-n-p) (lambda (_) nil))
                        ((symbol-function 'org-canvas--log-info)
                         (lambda (_l fmt &rest args)
                           (push (apply #'format fmt args) logged))))
                       (org-canvas--prune-runtime (list :feature "pages"
							:endpoint "pages" :file temp-file))
                (expect (car (last logged)) :not :to-match "protected")))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file)))))

  (it "deletes nothing when the user declines"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org"))
            (delete-called nil))
        (unwind-protect
            (progn
              (with-temp-file temp-file (insert "* Empty\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) '(((id . 2) (title . "Orphan")))))
                        ((symbol-function 'y-or-n-p) (lambda (_) nil))
                        ((symbol-function 'org-canvas--delete-items-queued)
                         (lambda (&rest _) (setq delete-called t) (cons 0 nil))))
                       (expect (org-canvas--prune-runtime (list :feature "pages"
								:endpoint "pages" :file temp-file))
                        :to-equal 0)
                (expect delete-called :to-be nil)))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file)))))

  (it "does not prompt when there are no orphans"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org")))
        (unwind-protect
            (progn
              (with-temp-file temp-file
                (insert "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) '(((id . 1) (title . "Kept")))))
                        ((symbol-function 'y-or-n-p)
                         (lambda (_) (error "Must not prompt"))))
                       (expect (org-canvas--prune-runtime (list :feature "pages"
								:endpoint "pages" :file temp-file))
                        :to-equal 0)))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file)))))

  (it "generates prune commands for every delete-all feature"
    (expect (fboundp 'org-canvas-prune-pages) :to-be-truthy)
    (expect (fboundp 'org-canvas-prune-assignments) :to-be-truthy)
    (expect (fboundp 'org-canvas-prune-quizzes) :to-be-truthy)
    (expect (fboundp 'org-canvas-prune-modules) :to-be-truthy)
    (expect (fboundp 'org-canvas-prune-calendar-events) :to-be-truthy)
    (expect (fboundp 'org-canvas-prune-group-categories) :to-be-truthy)))

(describe "org-canvas-define-delete-all macro validation"
  (it "errors when :endpoint is missing"
    (expect (macroexpand '(org-canvas-define-delete-all test-bad
                            :file some-file))
            :to-throw 'error '("org-canvas-define-delete-all: :endpoint is required")))

  (it "errors when :file is missing"
    (expect (macroexpand '(org-canvas-define-delete-all test-bad
                            :endpoint "items"))
            :to-throw 'error '("org-canvas-define-delete-all: :file is required")))

  (it "errors when :skip-fn comes without a :skip-reason (issue #319)"
    (expect (macroexpand '(org-canvas-define-delete-all test-bad
                            :endpoint "items" :file some-file
                            :skip-fn #'ignore))
            :to-throw 'error
            '("org-canvas-define-delete-all: :skip-fn needs a :skip-reason"))))

(describe "org-canvas--delete-log-skipped (issue #319)"
  (it "names the reason beside each skipped title"
    (let ((logged nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_l fmt &rest args)
                   (push (apply #'format fmt args) logged))))
        (org-canvas--delete-log-skipped
         '(((title . "Front") (front_page . t)) ((title . "Other")))
         (lambda (item) (alist-get 'front_page item)) 'title "front page")
        (org-canvas--delete-log-skipped
         '(((title . "Front") (front_page . t)))
         (lambda (item) (alist-get 'front_page item)) 'title))
      (expect (reverse logged)
              :to-equal '("Skipping: 'Front' (front page)" "Skipping: 'Front'")))))

(describe "org-canvas--feature-delete-skip (issue #319)"
  (it "prefers the delete pair and falls back on the skip pair"
    (expect (org-canvas--feature-delete-skip
             '(:skip-fn a :skip-reason "ra" :delete-skip-fn b :delete-skip-reason "rb"))
            :to-equal '(b . "rb"))
    (expect (org-canvas--feature-delete-skip '(:skip-fn a :skip-reason "ra"))
            :to-equal '(a . "ra"))
    (expect (org-canvas--feature-delete-skip '(:name "X"))
            :to-equal '(nil))))

(describe "org-canvas-define-delete-at-point macro validation"
  (it "errors when neither :endpoint nor :delete-url-fn provided"
    (expect (macroexpand '(org-canvas-define-delete-at-point test-bad))
            :to-throw 'error '("org-canvas-define-delete-at-point: :endpoint or :delete-url-fn required"))))

(describe "org-canvas--prune-runtime URL resolution"
  (it "lists through :list-url-fn and deletes through the default item URL"
    (with-org-canvas-test-config
      (let ((temp-file (make-temp-file "prune-" nil ".org"))
            (listed-url nil)
            (delete-url nil))
        (unwind-protect
            (progn
              (with-temp-file temp-file (insert "* Empty\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method url &rest _)
                           (setq listed-url url)
                           '(((id . 2) (title . "Orphan")))))
                        ((symbol-function 'y-or-n-p) (lambda (_) t))
                        ((symbol-function 'display-buffer) (lambda (&rest _) nil))
                        ((symbol-function 'org-canvas--delete-items-queued)
                         (lambda (items options)
                           (setq delete-url
                                 (funcall
                                  (org-canvas--delete-all-options-url-fn options)
                                  (alist-get 'id (car items))))
                           (cons (length items) nil))))
                       (expect (org-canvas--prune-runtime (list :feature "pages"
								:endpoint "pages" :file temp-file
								:list-url-fn (lambda () "https://canvas.test/api/v1/custom/pages")))
                        :to-equal 1))
              (expect listed-url :to-equal "https://canvas.test/api/v1/custom/pages")
              (expect delete-url :to-match "/pages/2\\'"))
          (let ((buf (find-buffer-visiting temp-file)))
            (when buf (kill-buffer buf)))
          (delete-file temp-file))))))

(describe "org-canvas--delete-spec"
  (it "fills the id, title and property defaults and leaves the rest"
    (let ((spec (org-canvas--delete-spec (list :feature "pages" :endpoint "pages"
                                               :skip-fn #'ignore))))
      (expect (plist-get spec :id-field) :to-be 'id)
      (expect (plist-get spec :title-field) :to-be 'title)
      (expect (plist-get spec :id-property) :to-equal "CANVAS_ID")
      (expect (plist-get spec :skip-fn) :to-be #'ignore)))

  (it "keeps the fields a module declares"
    (let ((spec (org-canvas--delete-spec (list :feature "pages" :endpoint "pages"
                                               :id-field 'url :id-property "CANVAS_URL"))))
      (expect (plist-get spec :id-field) :to-be 'url)
      (expect (plist-get spec :id-property) :to-equal "CANVAS_URL")))

  (it "does not modify the spec it was given"
    (let* ((given (list :feature "pages" :endpoint "pages"))
           (filled (org-canvas--delete-spec given)))
      (expect (plist-get filled :id-field) :to-be 'id)
      (expect (plist-get given :id-field) :to-be nil)))

  (it "names an unknown key and a missing feature or endpoint"
    (expect (org-canvas--delete-spec (list :feature "pages" :endpoint "pages" :skipfn #'ignore))
            :to-throw 'error)
    (expect (org-canvas--delete-spec (list :endpoint "pages")) :to-throw 'error)
    (expect (org-canvas--delete-spec (list :feature "pages")) :to-throw 'error)))

(describe "org-canvas-define-delete-all builds the spec its runners read"
  (it "hands the prune runtime the module's options under their own names"
    (let ((seen nil))
      (cl-letf (((symbol-function 'org-canvas--prune-runtime)
                 (lambda (spec) (setq seen spec) 0)))
        (org-canvas-prune-pages))
      (expect (plist-get seen :feature) :to-equal "pages")
      (expect (plist-get seen :endpoint) :to-equal "pages")
      (expect (plist-get seen :id-field) :to-be 'url)
      (expect (plist-get seen :id-property) :to-equal "CANVAS_URL")
      (expect (functionp (plist-get seen :skip-fn)) :to-be t)
      (expect (org-canvas--delete-spec seen) :not :to-throw))))

;;;; Delete by Heading (issue #525)

(defconst test-delete-headings--assignments
  "* Journal 06
:PROPERTIES:
:CANVAS_ID: 2497506
:LAST_SYNCED: [2026-01-01 Thu]
:END:

* Journal 07
:PROPERTIES:
:CANVAS_ID: 2497507
:END:

* Unsynced
"
  "An assignments.org for the delete-by-heading specs.")

(defmacro test-delete-headings--with-file (var content &rest body)
  "Run BODY with VAR, a temp Org file holding CONTENT, as assignments.org.
The pages file is the same file, so a page spec can name its headings."
  (declare (indent 2))
  `(let* ((,var (make-temp-file "delete-headings-" nil ".org" ,content))
          (org-canvas-assignments-file ,var)
          (org-canvas-pages-file ,var))
     (unwind-protect
         (with-test-api
           (cl-letf (((symbol-function 'display-buffer) #'ignore)
                     ((symbol-function 'message) #'ignore))
             ,@body))
       (let ((buf (find-buffer-visiting ,var)))
         (when buf
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-file ,var))))

(defun test-delete-headings--file-text (file)
  "Return FILE's text as saved on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(describe "org-canvas-delete-confirmed"
  (it "answers the delete confirmation without asking"
    (let ((asked nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) nil)))
        (let ((org-canvas-delete-confirmed t))
          (expect (org-canvas--delete-confirm "X") :to-be-truthy))
        (expect asked :to-be nil)
        (expect (org-canvas--delete-confirm "X") :to-be nil)
        (expect asked :to-be t))))

  (it "leaves every other question asked"
    (let ((asked nil) (noninteractive nil) (org-canvas-assume-yes nil)
          (org-canvas-delete-confirmed t))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) nil)))
        (expect (org-canvas--confirm "Overwrite? ") :to-be nil)
        (expect asked :to-be t)))))

(describe "org-canvas--delete-heading-fns"
  (it "holds a deleter for every feature with a delete at point"
    (expect (sort (mapcar #'car org-canvas--delete-heading-fns) #'string<)
            :to-equal
            '("announcement" "assignment" "assignment-group" "calendar-event"
              "discussion" "file" "grading-scheme" "group-category" "module"
              "page" "rubric")))

  (it "names a feature registry entry for every deleter"
    (dolist (entry org-canvas--delete-heading-fns)
      (expect (list (car entry)
                    (and (org-canvas--delete-heading-feature (car entry)) t))
              :to-equal (list (car entry) t)))))

(describe "org-canvas--delete-item-at-point post-delete-fn"
  (it "calls the post-delete function at the heading after the delete"
    (with-test-api
      (with-temp-org-buffer
       "* Item\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n"
       (org-back-to-heading)
       (let ((seen nil) (org-canvas-delete-confirmed t))
         (cl-letf (((symbol-function 'display-buffer) #'ignore))
           (expect (org-canvas--delete-item-at-point "item"
                                                     (org-canvas--delete-at-point-options :endpoint "items/%s"
                                                                                          :post-delete-fn (lambda (pom) (setq seen pom))))
                   :to-be 'deleted))
         (expect seen :to-equal (point)))))))

(describe "org-canvas--delete-heading-fn-for"
  (it "signals for a deleter whose feature is not registered"
    (let ((org-canvas--delete-heading-fns '(("widget" . ignore))))
      (expect (org-canvas--delete-heading-fn-for "widget")
              :to-throw 'error '("No feature widget")))))

(describe "org-canvas-delete-headings"
  (it "deletes each named heading, by title or Canvas id, and saves the file"
    (test-delete-headings--with-file file test-delete-headings--assignments
      (let* ((org-canvas-delete-confirmed t)
             (results (org-canvas-delete-headings
                       '((assignment . "Journal 06")
                         ("assignments" "2497507" canvas-id)))))
        (expect (mapcar (lambda (r) (plist-get r :outcome)) results)
                :to-equal '(deleted deleted))
        (expect (mapcar (lambda (r) (plist-get r :id)) results)
                :to-equal '("2497506" "2497507"))
        (expect (plist-get (car results) :id-property) :to-equal "CANVAS_ID")
        (expect-api-called 'DELETE "assignments/2497506")
        (expect-api-called 'DELETE "assignments/2497507")
        (let ((text (test-delete-headings--file-text file)))
          (expect text :to-match "^\\* Journal 06")
          (expect text :not :to-match "CANVAS_ID")))))

  (it "sends and writes nothing in a dry run, and asks nothing"
    (test-delete-headings--with-file file test-delete-headings--assignments
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (error "Must not ask"))))
        (let* ((org-canvas--dry-run t)
               (results (org-canvas-delete-headings '((assignment . "Journal 06")))))
          (expect (plist-get (car results) :outcome) :to-be 'dry-run)
          (expect (plist-get (car results) :id) :to-equal "2497506")
          (expect test-org-canvas-api-calls :to-be nil)
          (expect (test-delete-headings--file-text file)
                  :to-equal test-delete-headings--assignments)))))

  (it "refuses an unconfirmed run in batch before anything is read"
    (test-delete-headings--with-file _file test-delete-headings--assignments
      (let ((noninteractive t) (org-canvas-delete-confirmed nil))
        (expect (org-canvas-delete-headings '((assignment . "Journal 06")))
                :to-throw 'user-error)
        (expect test-org-canvas-api-calls :to-be nil))))

  (it "asks for each heading outside batch, a no leaving it alone"
    (test-delete-headings--with-file file test-delete-headings--assignments
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (let* ((noninteractive nil)
               (results (org-canvas-delete-headings '((assignment . "Journal 06")))))
          (expect (plist-get (car results) :outcome) :to-be 'declined)
          (expect (cl-remove 'GET test-org-canvas-api-calls :key #'car)
                  :to-be nil)
          (expect (test-delete-headings--file-text file) :to-match "2497506")))))

  (it "reports a missing heading or a refused delete, and runs the next"
    (test-delete-headings--with-file file test-delete-headings--assignments
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (when (string-match-p "2497506" url) (error "Forbidden"))
                   ;; Journal 07's snapshot reads it first (#669)
                   (when (eq method 'GET) '((id . 2497507))))))
        (let* ((org-canvas-delete-confirmed t)
               (results (org-canvas-delete-headings
                         '((assignment . "No Such")
                           (assignment . "Unsynced")
                           (assignment . "Journal 06")
                           (assignment . "Journal 07")))))
          (expect (mapcar (lambda (r) (plist-get r :outcome)) results)
                  :to-equal '(failed failed failed deleted))
          (expect (plist-get (car results) :error) :to-match "No assignment heading")
          (expect (plist-get (nth 1 results) :error) :to-match "No CANVAS_ID")
          (expect (test-delete-headings--file-text file) :to-match "2497506")))))

  (it "matches a page by its CANVAS_URL"
    (test-delete-headings--with-file _file "* Week 1\n:PROPERTIES:\n:CANVAS_URL: week-1\n:END:\n"
      (let* ((org-canvas-delete-confirmed t)
             (results (org-canvas-delete-headings '(("pages" "week-1" canvas-id)))))
        (expect (plist-get (car results) :outcome) :to-be 'deleted)
        (expect (plist-get (car results) :id-property) :to-equal "CANVAS_URL")
        (expect-api-called 'DELETE "pages/week-1"))))

  (it "snapshots the object as Canvas holds it before its DELETE (#669)"
    (with-delete-snapshot-dir
      (test-delete-headings--with-file _file test-delete-headings--assignments
        (let ((order nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _)
                       (push (list method url
                                   (length (directory-files snapshot-dir nil "\\.json\\'")))
                             order)
                       (when (eq method 'GET)
                         '((id . 2497506) (name . "Journal 06"))))))
            (let* ((org-canvas-delete-confirmed t)
                   (results (org-canvas-delete-headings
                             '((assignment . "Journal 06")))))
              (expect (plist-get (car results) :outcome) :to-be 'deleted)))
          ;; Named by the registry's feature, as the drift report's
          ;; delete names its file, not by the singular "assignment"
          (let ((files (directory-files snapshot-dir t "[0-9]-assignments-2497506\\.json\\'")))
            (expect (length files) :to-equal 1)
            (expect (alist-get 'name (json-read-file (car files)))
                    :to-equal "Journal 06"))
          ;; The GET came first, and the file was there before the DELETE.
          (expect (mapcar (lambda (c) (list (car c) (nth 2 c))) (reverse order))
                  :to-equal '((GET 0) (DELETE 1)))))))

  (it "names the registry's feature for a delete's snapshot, else the singular"
    (expect (org-canvas--delete-registry-name "assignment") :to-equal "Assignments")
    (expect (org-canvas--delete-registry-name "group-category")
            :to-equal "Group Categories")
    (expect (org-canvas--delete-registry-name "no-such-thing")
            :to-equal "no-such-thing"))

  (it "keeps the item when its snapshot cannot be written (#669)"
    (with-delete-snapshot-dir
      (test-delete-headings--with-file file test-delete-headings--assignments
        (cl-letf (((symbol-function 'org-canvas--diff-snapshot-write)
                   (lambda (&rest _) (error "Disk full"))))
          (let* ((org-canvas-delete-confirmed t)
                 (results (org-canvas-delete-headings
                           '((assignment . "Journal 06")))))
            (expect (plist-get (car results) :outcome) :to-be 'failed)
            (expect (test-org-canvas-api-called-p 'DELETE "assignments/2497506")
                    :to-be nil)
            (expect (test-delete-headings--file-text file) :to-match "2497506"))))))

  (it "keeps the item when Canvas returns nothing to snapshot (#669)"
    (with-delete-snapshot-dir
      (test-delete-headings--with-file _file test-delete-headings--assignments
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _)
                     (when (eq method 'DELETE) (error "Must not delete"))
                     nil)))
          (let* ((org-canvas-delete-confirmed t)
                 (results (org-canvas-delete-headings
                           '((assignment . "Journal 06")))))
            (expect (plist-get (car results) :outcome) :to-be 'failed)
            (expect (directory-files snapshot-dir nil "\\.json\\'")
                    :to-be nil))))))

  (it "writes no snapshot on a read-only course (#669)"
    (with-delete-snapshot-dir
      (test-delete-headings--with-file _file test-delete-headings--assignments
        (let* ((org-canvas-delete-confirmed t)
               (org-canvas-read-only t)
               (results (org-canvas-delete-headings
                         '((assignment . "Journal 06")))))
          (expect (plist-get (car results) :outcome) :to-be 'failed)
          (expect test-org-canvas-api-calls :to-be nil)
          (expect (directory-files snapshot-dir nil "\\.json\\'")
                  :to-be nil)))))

  (it "writes no snapshot in a dry run (#669)"
    (with-delete-snapshot-dir
      (test-delete-headings--with-file _file test-delete-headings--assignments
        (let ((org-canvas--dry-run t))
          (org-canvas-delete-headings '((assignment . "Journal 06")))
          (expect (directory-files snapshot-dir nil "\\.json\\'")
                  :to-be nil)))))

  (it "stops on a feature with no delete before anything runs"
    (test-delete-headings--with-file _file test-delete-headings--assignments
      (let ((org-canvas-delete-confirmed t))
        (expect (org-canvas-delete-headings '((assignment . "Journal 06")
                                              (quiz . "Q")))
                :to-throw 'user-error)
        (expect test-org-canvas-api-calls :to-be nil)))))


;;;; The lifecycle decisions of issue #695

(describe "a delete at point saves its file (issue #695)"
  (it "leaves no stamp of the deleted item on disk"
    (test-delete-headings--with-file file test-delete-headings--assignments
      (with-delete-snapshot-dir
        (let ((org-canvas-delete-confirmed t))
          (with-current-buffer (org-canvas--find-file-noselect file)
            (goto-char (point-min))
            (search-forward "Journal 06")
            (expect (org-canvas-delete-assignment-at-point) :to-be 'deleted)
            (expect (buffer-modified-p) :to-be nil))
          (let ((text (test-delete-headings--file-text file)))
            (expect text :not :to-match "2497506")
            (expect text :to-match "2497507")))))))

(defun test-delete-695--pages (&rest _)
  "Answer a listing with one page a heading claims and one no heading does."
  '(((id . 1) (title . "Kept"))
    ((id . 2) (title . "Orphan A"))))

(describe "a delete-all and a prune under a dry run (issue #695)"
  (it "lists and logs a delete-all's items, sending, snapshotting and clearing nothing"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((file (make-temp-file "dry-delete-" nil ".org"
                                    "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
              (sent nil) (logged nil) (said nil))
          (unwind-protect
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         #'test-delete-695--pages)
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _) (push (cons method url) sent) nil))
                        ((symbol-function 'org-canvas--log-info)
                         (lambda (_logger fmt &rest args)
                           (push (apply #'format fmt args) logged)))
                        ((symbol-function 'message)
                         (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _) (error "A dry run must not ask")))
                        ((symbol-function 'display-buffer) #'ignore))
                (let ((org-canvas--dry-run t))
                  (expect (org-canvas--delete-all-runtime
                           (list :feature "pages" :endpoint "pages" :file file))
                          :to-be nil))
                (expect sent :to-be nil)
                (expect (directory-files snapshot-dir nil "\\.json\\'") :to-be nil)
                (expect (test-delete-headings--file-text file) :to-match "CANVAS_ID: 1")
                (expect logged :to-contain "[DRY-RUN] Would delete pages 'Orphan A' (ID: 2)")
                (expect (car said) :to-equal "Would delete 2 pages (dry run); nothing sent."))
            (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
            (delete-file file))))))

  (it "asks nothing in a generated delete-all under a dry run"
    (let ((org-canvas--dry-run t) (org-canvas--inhibit-log-clear nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "A dry run must not ask"))))
        (expect (org-canvas--delete-all-confirm "pages" "pages.org") :to-be nil))))

  (it "logs a prune's orphans, asking and sending nothing"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((file (make-temp-file "dry-prune-" nil ".org"
                                    "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
              (sent nil) (logged nil))
          (unwind-protect
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         #'test-delete-695--pages)
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _) (push (cons method url) sent) nil))
                        ((symbol-function 'org-canvas--log-info)
                         (lambda (_logger fmt &rest args)
                           (push (apply #'format fmt args) logged)))
                        ((symbol-function 'org-canvas--log-warning) #'ignore)
                        ((symbol-function 'message) #'ignore)
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _) (error "A dry run must not ask"))))
                (let ((org-canvas--dry-run t))
                  (expect (org-canvas--prune-runtime
                           (list :feature "pages" :endpoint "pages" :file file))
                          :to-equal 0))
                (expect sent :to-be nil)
                (expect (directory-files snapshot-dir nil "\\.json\\'") :to-be nil)
                (expect logged :to-contain "[DRY-RUN] Would delete pages 'Orphan A' (ID: 2)")
                (expect logged :not :to-contain "[DRY-RUN] Would delete pages 'Kept' (ID: 1)"))
            (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
            (delete-file file)))))))

(describe "a prune snapshots its orphans (issue #695)"
  (it "writes <time>-FEATURE-orphans.json before the first DELETE and names it"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((file (make-temp-file "prune-snap-" nil ".org"
                                    "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
              (deleted-before-snapshot nil) (said nil))
          (unwind-protect
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         #'test-delete-695--pages)
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (method _url &rest _)
                           (when (and (eq method 'DELETE)
                                      (null (directory-files snapshot-dir nil "\\.json\\'")))
                             (setq deleted-before-snapshot t))
                           nil))
                        ((symbol-function 'message)
                         (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'y-or-n-p) (lambda (_) t)))
                (expect (org-canvas--prune-runtime
                         (list :feature "pages" :endpoint "pages" :file file))
                        :to-equal 1)
                (expect deleted-before-snapshot :to-be nil)
                (let ((files (directory-files snapshot-dir t "-pages-orphans\\.json\\'")))
                  (expect (length files) :to-equal 1)
                  (expect (test-org-canvas-delete--snapshot-titles (car files))
                          :to-equal '("Orphan A")))
                (expect (car said)
                        :to-match "Pruned 1 orphaned pages from Canvas; its JSON is in .+-pages-orphans\\.json\\."))
            (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
            (delete-file file)))))))

(provide 'org-canvas-core-delete-test)
;;;; The questions name the course and the students' work (walkthrough D-F4)

(cl-defun test-delete-question--ask (fn replies)
  "Return the prompts FN puts to `y-or-n-p' and `yes-or-no-p', oldest first.
Every answer is no.  REPLIES is an alist of (URL-PATTERN . REPLY); a
REPLY of `fail' signals.  A request that is not a GET signals."
  (let ((asked nil))
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (unless (eq method 'GET) (error "Must not write"))
                   (let ((reply (cdr (cl-assoc-if
                                      (lambda (re) (string-match-p re url))
                                      replies))))
                     (if (eq reply 'fail) (error "HTTP 500") reply))))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt asked) nil))
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (push (concat "typed: " prompt) asked) nil))
                ((symbol-function 'message) #'ignore))
        (condition-case nil (funcall fn) (user-error nil))))
    (nreverse asked)))

(describe "a delete question names the course and the student work"
  (it "names the course by title and id in a one-type delete-all"
    (let ((org-canvas--inhibit-log-clear nil))
      (let ((prompt (car (test-delete-question--ask
                          (lambda () (org-canvas--delete-all-confirm
                                      "assignments" "assignments.org"))
                          '(("/courses/99999/?\\'" . ((name . "DS 101"))))))))
        (expect prompt :to-match "ALL 0 assignments in Canvas course 'DS 101' (id 99999)")
        (expect prompt :to-match "web UI included, with the students' submissions and grades\\."))
      (let ((prompt (car (test-delete-question--ask
                          (lambda () (org-canvas--delete-all-confirm
                                      "pages" "pages.org"))
                          '(("" . fail))))))
        (expect prompt :to-match "course 99999 (its title could not be read)")
        (expect prompt :not :to-match "submissions"))))

  (it "says what goes with each type that holds student work"
    (expect (mapcar #'org-canvas--delete-all-loss
                    '("quizzes" "discussions" "announcements" "assignment-groups" "files"))
            :to-equal '(", with the students' submissions and grades"
                        ", with the students' replies and any grades on them"
                        ", with the replies to them"
                        ", with the assignments in them and their submissions and grades"
                        "")))

  (it "counts an assignment's submissions and scores before a delete at point"
    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _)
                 '(((workflow_state . "graded") (submitted_at . "2026-09-01T00:00:00Z")
                    (score . 5))
                   ((workflow_state . "submitted")
                    (submitted_at . "2026-09-01T00:00:00Z"))))))
      (with-temp-org-buffer "* Essay 1\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n"
        (org-back-to-heading)
        (expect (test-delete-question--ask
                 #'org-canvas-delete-assignment-at-point
                 '(("assignments/7" . ((id . 7) (has_submitted_submissions . t)))))
                :to-equal
                '("Delete 'Essay 1' from Canvas course 99999 (its title could not be read), although the assignment has 2 submission(s) and 1 score(s)? ")))))

  (it "asks plainly when no student has work on it, and says when it cannot tell"
    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _) nil)))
      (with-temp-org-buffer "* Essay 1\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n"
        (org-back-to-heading)
        (expect (test-delete-question--ask
                 #'org-canvas-delete-assignment-at-point
                 '(("assignments/7" . ((id . 7)))))
                :to-equal '("Delete 'Essay 1' from Canvas course 99999 (its title could not be read)? "))
        (expect (car (test-delete-question--ask
                      #'org-canvas-delete-assignment-at-point '(("" . fail))))
                :to-match "although whether it holds student work could not be checked"))))

  (it "names a discussion's replies and an assignment group's assignments"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method url &rest _)
                   (cond ((string-match-p "assignment_groups" url)
                          '((id . 5) (assignments . [((id . 1)) ((id . 2))])))
                         ((string-match-p "pages" url) '((url . "a")))
                         (t '((id . 6) (discussion_subentry_count . 1)))))))
        (expect (org-canvas--delete-named-loss "discussion" "6" "https://x/discussion_topics/6")
                :to-equal "it has 1 reply")
        (expect (org-canvas--delete-named-loss "assignment-group" "5" "https://x/assignment_groups/5")
                :to-equal "it holds 2 assignment(s), which Canvas deletes with it")
        (expect (org-canvas--delete-named-loss "page" "a" "https://x/pages/a")
                :to-be nil))))

  (it "asks a graded quiz's assignment for student work"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((id . 8) (graded_submissions_exist . t)))))
        (expect (org-canvas--delete-item-loss '((id . 3) (assignment_id . 8)))
                :to-equal "it has grades")
        (expect (org-canvas--delete-item-loss '((id . 3) (assignment_id . :null)))
                :to-be nil))))

  (it "says so when a graded item's assignment cannot be read"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (error "HTTP 500"))))
        (expect (org-canvas--delete-item-loss '((id . 3) (assignment_id . 8)))
                :to-equal "whether it holds student work could not be checked"))))

  (it "holds back an item with student work in a prune, naming the course and why"
    (let ((org-canvas-assignments-file
           (make-temp-file "prune-ask-" nil ".org"
                           "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n")))
      (unwind-protect
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (&rest _)
                       '(((id . 1) (name . "Kept"))
                         ((id . 2) (name . "Lab") (has_submitted_submissions . t))
                         ((id . 3) (name . "Old"))))))
            (let ((prompt (car (test-delete-question--ask
                                #'org-canvas-prune-assignments
                                '(("/courses/99999/?\\'" . ((name . "DS 101"))))))))
              (expect prompt :to-match "from Canvas course 'DS 101' (id 99999)")
              (expect prompt :to-match "Prune 1 orphaned .*('Old')\\? ")
              (expect prompt :to-match "Held back: 'Lab' (students have submitted work to it)")))
        (let ((buf (find-buffer-visiting org-canvas-assignments-file)))
          (when buf (kill-buffer buf)))
        (delete-file org-canvas-assignments-file)))))

;;;; What the later findings added (H-L1, H-L4, HW-F2, HW-F14)

(defmacro test-delete-canvas (replies &rest body)
  "Run BODY against a Canvas answering a GET from REPLIES, else nothing.
REPLIES is an alist of (URL-REGEXP . REPLY); `requests' collects
\(METHOD URL), newest first, and `said' the messages."
  (declare (indent 1))
  `(let ((requests nil) (said nil))
     (with-org-canvas-test-config
       (let ((answer (lambda (method url &rest _)
                       (push (list method url) requests)
                       (let ((reply (cdr (cl-assoc-if
                                          (lambda (re) (string-match-p re url))
                                          ,replies))))
                         (if (eq (car-safe reply) 'signal)
                             (signal (nth 1 reply) (nth 2 reply))
                           reply)))))
         (cl-letf (((symbol-function 'org-canvas-api-request) answer)
                   ((symbol-function 'org-canvas-api-request-all-pages) answer)
                   ((symbol-function 'display-buffer) #'ignore)
                   ((symbol-function 'message)
                    (lambda (fmt &rest args)
                      (when fmt (push (apply #'format fmt args) said)))))
           ,@body)))))

(describe "what a delete takes, by type (H-L4)"
  (it "counts a group category's groups, stated or read"
    (test-delete-canvas '(("group_categories/7/groups" . (((id . 1)) ((id . 2)))))
      (expect (org-canvas--delete-item-loss '((id . 6) (groups_count . 12)) 'category)
              :to-match "it holds 12 group(s) of students")
      (expect requests :to-be nil)
      (expect (org-canvas--delete-item-loss '((id . 7)) 'category)
              :to-match "it holds 2 group(s)")
      (expect (org-canvas--delete-item-loss '((id . 8)) 'category) :to-be nil)))

  (it "asks an ungraded quiz for its attempts, and not one made for extra time"
    (test-delete-canvas
        '(("quizzes/7/submissions" . ((quiz_submissions . [((workflow_state . "complete"))])))
          ("quizzes/8/submissions" . ((quiz_submissions . [((workflow_state . "settings_only"))]))))
      (expect (org-canvas--delete-item-loss '((id . 7) (quiz_type . "survey")))
              :to-equal "students have answered it")
      (expect (org-canvas--delete-item-loss '((id . 8) (quiz_type . "practice_quiz")))
              :to-be nil)))

  (it "names the assignments a rubric grades"
    (test-delete-canvas
        '(("rubrics/7" . ((id . 7) (associations . [((association_type . "Assignment")
                                                     (association_id . 61))]))))
      (expect (org-canvas--delete-item-loss '((id . 7)) 'rubric)
              :to-equal "the rubric grades assignment(s) 61")
      (setq requests nil)
      (expect (org-canvas--delete-item-loss '((id . 7) (associations . [])) 'rubric)
              :to-be nil)
      (expect requests :to-be nil)))

  (it "knows a type by any spelling of its name"
    (expect (mapcar #'org-canvas--delete-loss-kind
                    '("Assignment Groups" "assignment-group" "group-categories"
                      "group-category" "Rubrics" "pages" nil))
            :to-equal '(group group category category rubric nil nil)))

  (it "is said by the delete at point of a group category"
    (with-temp-org-buffer "* Project Teams\n:PROPERTIES:\n:CANVAS_ID: 6\n:END:\n"
      (org-back-to-heading)
      (expect (car (test-delete-question--ask
                    #'org-canvas-delete-group-category-at-point
                    '(("group_categories/6\\'" . ((id . 6) (groups_count . 12))))))
              :to-match "although it holds 12 group(s) of students"))))

(describe "a prune holds back what the orphan cleanup holds back (HW-F2)"
  (defconst test-prune-holds--items
    '(((id . 2) (name . "Lab") (has_submitted_submissions . t))
      ((id . 3) (name . "Essay 2"))
      ((id . 4) (name . "Old"))))

  (defun test-prune-holds--run (items)
    "Prune assignments on a Canvas holding ITEMS, answering yes.
Return a plist of :count, :deleted, :asked and :said."
    (with-test-course (dir :files '(("assignments.org" . "* Essay 2\n\nMine.\n")))
      (with-delete-snapshot-dir
        (let ((asked nil))
          (test-delete-canvas `(("/assignments\\'" . ,items))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (push p asked) t)))
              (let ((count (org-canvas-prune-assignments)))
                (list :count count :asked asked :said (car said)
                      :deleted (mapcar #'cadr (cl-remove 'DELETE requests
                                                         :key #'car :test-not #'eq))))))))))

  (it "deletes the leftover, and neither the submitted one nor the one whose heading lost its id"
    (let ((run (test-prune-holds--run test-prune-holds--items)))
      (expect (plist-get run :count) :to-equal 1)
      (expect (length (plist-get run :deleted)) :to-equal 1)
      (expect (car (plist-get run :deleted)) :to-match "assignments/4\\'")
      (expect (car (plist-get run :asked)) :to-match "'Essay 2' (unlinked, not deleted")
      (expect (car (plist-get run :asked)) :to-match "'Lab' (students have submitted")))

  (it "asks nothing when every orphan is held back, and says why"
    (let ((run (test-prune-holds--run (butlast test-prune-holds--items))))
      (expect (plist-get run :count) :to-equal 0)
      (expect (plist-get run :asked) :to-be nil)
      (expect (plist-get run :said) :to-match "every orphaned assignments was held back.*Essay 2")))

  (it "falls back to the student work alone for a type no registry knows"
    (test-delete-canvas nil
      (expect (mapcar #'cdr (org-canvas--prune-holds
                             '(:feature "widgets" :title-field name) test-prune-holds--items))
              :to-equal '("students have submitted work to it")))))

(describe "the delete questions say the same things (HW-F14)"
  (it "wants a typed yes for one type, and says how many go"
    (let ((org-canvas--inhibit-log-clear nil))
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) '(((id . 1) (name . "A"))
                                     ((id . 2) (name . "B"))
                                     ((id . 3) (name . "Q") (quiz_id . 9)
                                      (submission_types . ["online_quiz"]))))))
        (expect (car (test-delete-question--ask
                      (lambda () (org-canvas--delete-all-confirm
                                  "assignments" "assignments.org"))
                      nil))
                :to-match "\\`typed: .*Delete ALL 2 assignments in Canvas course"))))

  (it "says an item is already gone, and keeps the heading's stamps"
    (with-temp-org-buffer "* Essay 1\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n"
      (org-back-to-heading)
      (let ((asked nil))
        (test-delete-canvas
            '(("assignments/7" . (signal org-canvas-api-error
                                         ("API error: not found (HTTP 404)"))))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (push p asked) t)))
            (expect (org-canvas-delete-assignment-at-point) :to-be nil))
          (expect (car asked) :not :to-match "could not be checked")
          (expect (car said) :to-match "Assignment 'Essay 1' is already gone from Canvas; nothing was deleted")))
      (expect (org-entry-get (point) "CANVAS_ID") :to-equal "7"))))

;;; org-canvas-core-delete-test.el ends here
