;;; org-canvas-outcomes-test.el --- Buttercup tests for outcomes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-outcomes)

;;;; Helper Functions

(describe "org-canvas--outcome-get-root-group-id (mocked)"
  (it "returns root group id from API"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("root_outcome_group" . ((id . 12345) (title . "Root")))))
      (let ((result (org-canvas--outcome-get-root-group-id)))
        (expect result :to-equal 12345))))

  (it "calls the correct endpoint"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("root_outcome_group" . ((id . 99)))))
      (org-canvas--outcome-get-root-group-id)
      (expect-api-called 'GET "root_outcome_group"))))

(describe "org-canvas--outcome-parse-ratings"
  (it "parses rating list items"
    (with-temp-org-buffer
     "* Group
** Outcome
:PROPERTIES:
:END:

Description text.

- [4] Exceeds Expectations
- [3] Meets Expectations
- [2] Approaching
- [1] Does Not Meet
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((ratings (org-canvas--outcome-parse-ratings)))
       (expect (length ratings) :to-equal 4)
       (expect (alist-get 'points (nth 0 ratings)) :to-equal 4)
       (expect (alist-get 'description (nth 0 ratings)) :to-equal "Exceeds Expectations")
       (expect (alist-get 'points (nth 3 ratings)) :to-equal 1))))

  (it "reads points with decimals (issue #728)"
    (with-temp-org-buffer
     "* Group
** Outcome
- [2.5] Partial
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((ratings (org-canvas--outcome-parse-ratings)))
       (expect (alist-get 'points (car ratings)) :to-equal 2.5)
       (expect (alist-get 'description (car ratings)) :to-equal "Partial"))))

  (it "returns empty list when no ratings"
    (with-temp-org-buffer
     "* Group
** Outcome
:PROPERTIES:
:END:

Just description, no ratings.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((ratings (org-canvas--outcome-parse-ratings)))
       (expect ratings :to-equal nil)))))

(describe "org-canvas--outcome-get-description"
  (it "extracts description text"
    (with-temp-org-buffer
     "* Group
** Outcome
:PROPERTIES:
:END:

Students will be able to demonstrate understanding.

- [4] Excellent
- [3] Good
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((desc (org-canvas--outcome-get-description)))
       (expect desc :to-match "demonstrate understanding"))))

  (it "excludes property drawer"
    (with-temp-org-buffer
     "* Group
** Outcome
:PROPERTIES:
:CALCULATION_METHOD: highest
:END:

Description text.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((desc (org-canvas--outcome-get-description)))
       (expect desc :not :to-match "CALCULATION_METHOD")
       (expect desc :to-match "Description text")))))

;;;; Transform Props

(describe "org-canvas--outcome-group-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--outcome-group-transform-props
                   '(:title-raw "Communication Skills [2/3]" :canvas-id nil))))
      (expect (plist-get result :title) :to-equal "Communication Skills")))

  (it "passes through plain title unchanged"
    (let ((result (org-canvas--outcome-group-transform-props
                   '(:title-raw "Writing" :canvas-id nil))))
      (expect (plist-get result :title) :to-equal "Writing")))

  (it "passes through canvas-id"
    (let ((result (org-canvas--outcome-group-transform-props
                   '(:title-raw "Group" :canvas-id "11111"))))
      (expect (plist-get result :canvas-id) :to-equal "11111")))

  (it "passes through nil canvas-id for new groups"
    (let ((result (org-canvas--outcome-group-transform-props
                   '(:title-raw "Group" :canvas-id nil))))
      (expect (plist-get result :canvas-id) :to-be nil))))

(describe "org-canvas--outcome-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome [1/2]" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :title) :to-equal "Outcome")))

  (it "passes through canvas-id"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id "22222"
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :canvas-id) :to-equal "22222")))

  (it "converts calculation-int-raw to number"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "decaying_average"
                     :calculation-int-raw "65"
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :calculation_int) :to-equal 65)))

  (it "leaves calculation_int nil when raw is nil"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :calculation_int) :to-be nil)))

  (it "converts mastery-points-raw to number"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw "3"
                     :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :mastery_points) :to-equal 3)))

  (it "leaves mastery_points nil when raw is nil"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :mastery_points) :to-be nil)))

  (it "passes through ratings unchanged"
    (let* ((ratings '(((points . 4) (description . "Exceeds"))
                      ((points . 3) (description . "Meets"))))
           (result (org-canvas--outcome-transform-props
                    (list :title-raw "Outcome" :canvas-id nil
                          :calculation-method "highest" :calculation-int-raw nil
                          :mastery-points-raw nil :description ""
                          :ratings ratings :parent-group-id-raw nil))))
      (expect (plist-get result :ratings) :to-equal ratings)))

  (it "converts parent-group-id-raw to number"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw "100"))))
      (expect (plist-get result :parent-group-id) :to-equal 100)))

  (it "leaves parent-group-id nil when raw is nil"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :parent-group-id) :to-be nil)))

  (it "passes through description unchanged"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "highest" :calculation-int-raw nil
                     :mastery-points-raw nil
                     :description "Students will write clearly."
                     :ratings nil :parent-group-id-raw nil))))
      (expect (plist-get result :description) :to-equal "Students will write clearly.")))

  (it "passes through calculation_method as :calculation_method"
    (let ((result (org-canvas--outcome-transform-props
                   '(:title-raw "Outcome" :canvas-id nil
                     :calculation-method "n_mastery" :calculation-int-raw "5"
                     :mastery-points-raw nil :description "" :ratings nil
                     :parent-group-id-raw nil))))
      (expect (plist-get result :calculation_method) :to-equal "n_mastery"))))

;;;; Stage 1: Parse Outcome Group Entry

(describe "org-canvas--outcome-group-parse-entry"
  (it "extracts outcome group title from heading"
    (with-temp-org-buffer
     "* Communication Skills
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-group-parse-entry)))
       (expect (plist-get data :title) :to-equal "Communication Skills"))))

  (it "errors on empty title"
    (with-temp-org-buffer
     (concat "* " "\n:PROPERTIES:\n:END:\n")
     (org-back-to-heading)
     (expect (org-canvas--outcome-group-parse-entry) :to-throw 'error)))

  (it "extracts canvas-id when present"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 11111
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-group-parse-entry)))
       (expect (plist-get data :canvas-id) :to-equal "11111"))))

  (it "returns nil canvas-id for new groups"
    (with-temp-org-buffer
     "* New Group
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-group-parse-entry)))
       (expect (plist-get data :canvas-id) :to-be nil))))

  (it "includes pom in data"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-group-parse-entry)))
       (expect (plist-get data :pom) :to-be-truthy)))))

;;;; Stage 1: Parse Outcome Entry

(describe "org-canvas--outcome-parse-entry"
  (it "extracts outcome title from heading"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Written Communication
:PROPERTIES:
:END:

Students will write clearly.

- [4] Excellent
- [3] Good
"
     (search-forward "Written Communication")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :title) :to-equal "Written Communication"))))

  (it "errors on empty title"
    (with-temp-org-buffer
     (concat "* Group\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
             "** " "\n:PROPERTIES:\n:END:\n\nDescription.\n\n- [4] Good\n")
     (search-forward "** ")
     (org-back-to-heading)
     (expect (org-canvas--outcome-parse-entry) :to-throw 'error)))

  (it "extracts canvas-id when present"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:CANVAS_ID: 22222
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :canvas-id) :to-equal "22222"))))

  (it "leaves calculation_method nil when the heading writes none (issue #728)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :calculation_method) :to-be nil))))

  (it "parses custom calculation_method"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:CALCULATION_METHOD: decaying_average
:CALCULATION_INT: 65
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :calculation_method) :to-equal "decaying_average")
       (expect (plist-get data :calculation_int) :to-equal 65))))

  (it "parses mastery_points"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:MASTERY_POINTS: 3
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :mastery_points) :to-equal 3))))

  (it "extracts ratings"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Description.

- [4] Exceeds
- [3] Meets
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :ratings) :to-be-truthy)
       (expect (length (plist-get data :ratings)) :to-equal 2))))

  (it "gets parent-group-id from parent heading"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 99999
:END:
** Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :parent-group-id) :to-equal 99999))))

  (it "returns nil canvas-id for new outcomes"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** New Outcome
:PROPERTIES:
:END:

Description.
"
     (search-forward "New Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :canvas-id) :to-be nil))))

  (it "includes pom in data"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :pom) :to-be-truthy))))

  (it "extracts description text"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Students will demonstrate critical thinking skills.

- [4] Excellent
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :description) :to-match "critical thinking"))))

  (it "returns nil parent-group-id when parent has no canvas-id"
    (with-temp-org-buffer
     "* Unsynced Group
:PROPERTIES:
:END:
** Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :parent-group-id) :to-be nil))))

  (it "defaults mastery_points to nil when not specified"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :mastery_points) :to-be nil)))))

;;;; Stage 2: Build Outcome Group Payload

(describe "org-canvas--outcome-group-build-payload"
  (it "includes title"
    (let* ((data '(:title "My Group"))
           (payload (org-canvas--outcome-group-build-payload data)))
      (expect (alist-get 'title payload) :to-equal "My Group")))

  (it "returns alist format"
    (let* ((data '(:title "Test Group"))
           (payload (org-canvas--outcome-group-build-payload data)))
      (expect (listp payload) :to-be t)
      (expect (consp (car payload)) :to-be t))))

;;;; Stage 2: Build Outcome Payload

(describe "org-canvas--outcome-build-payload"
  (it "includes title"
    (let* ((data '(:title "My Outcome" :description "" :calculation_method "highest"))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'title payload) :to-equal "My Outcome")))

  (it "includes description"
    (let* ((data '(:title "Test" :description "Students will learn." :calculation_method "highest"))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'description payload) :to-equal "Students will learn.")))

  (it "includes calculation_method"
    (let* ((data '(:title "Test" :description "" :calculation_method "decaying_average"))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'calculation_method payload) :to-equal "decaying_average")))

  (it "excludes calculation_method and calculation_int when the heading writes no method (issue #728)"
    (let* ((data '(:title "Test" :description "" :calculation_int 65))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (assoc 'calculation_method payload) :to-be nil)
      (expect (assoc 'calculation_int payload) :to-be nil)))

  (it "includes calculation_int when appropriate"
    (let* ((data '(:title "Test" :description "" :calculation_method "decaying_average" :calculation_int 65))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'calculation_int payload) :to-equal 65)))

  (it "includes mastery_points"
    (let* ((data '(:title "Test" :description "" :calculation_method "highest" :mastery_points 3))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'mastery_points payload) :to-equal 3)))

  (it "includes ratings"
    (let* ((data '(:title "Test" :description "" :calculation_method "highest"
                   :ratings (((points . 4) (description . "Excellent"))
                             ((points . 3) (description . "Good")))))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'ratings payload) :to-be-truthy)
      (expect (length (alist-get 'ratings payload)) :to-equal 2)))

  (it "excludes calculation_int when nil"
    (let* ((data '(:title "Test" :description "" :calculation_method "highest" :calculation_int nil))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (assoc 'calculation_int payload) :to-be nil)))

  (it "excludes ratings when empty"
    (let* ((data '(:title "Test" :description "" :calculation_method "highest" :ratings nil))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (assoc 'ratings payload) :to-be nil)))

  (it "excludes mastery_points when nil"
    (let* ((data '(:title "Test" :description "" :calculation_method "highest" :mastery_points nil))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (assoc 'mastery_points payload) :to-be nil)))

  (it "defaults description to empty string"
    (let* ((data '(:title "Test" :description nil :calculation_method "highest"))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'description payload) :to-equal ""))))

;;;; Stage 3: Search Functions (mocked)

(describe "org-canvas--outcome-group-search-by-title (mocked)"
  (it "searches subgroups endpoint"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups/100/subgroups" . [((id . 200) (title . "Skills"))
                                                 ((id . 201) (title . "Knowledge"))])))
      (org-canvas--outcome-group-search-by-title "Skills" 100)
      (expect-api-called 'GET "outcome_groups/100/subgroups")))

  (it "returns matching group"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . [((id . 200) (title . "Skills"))
                                   ((id . 201) (title . "Knowledge"))])))
      (let ((result (org-canvas--outcome-group-search-by-title "Skills" 100)))
        (expect (alist-get 'id result) :to-equal 200))))

  (it "returns nil when not found"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . [((id . 200) (title . "Other"))])))
      (let ((result (org-canvas--outcome-group-search-by-title "Missing" 100)))
        (expect result :to-be nil))))

  (it "returns nil on API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("API Error")))))
        (let ((result (org-canvas--outcome-group-search-by-title "Any" 100)))
          (expect result :to-be nil))))))

(describe "org-canvas--outcome-search-by-title (mocked)"
  (it "searches outcomes in group"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups/100/outcomes" . [((outcome . ((id . 300) (title . "Writing"))))])))
      (org-canvas--outcome-search-by-title "Writing" 100)
      (expect-api-called 'GET "outcome_groups/100/outcomes")))

  (it "returns matching outcome"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . [((outcome . ((id . 300) (title . "Writing"))))
                                   ((outcome . ((id . 301) (title . "Reading"))))])))
      (let ((result (org-canvas--outcome-search-by-title "Writing" 100)))
        (expect (alist-get 'id result) :to-equal 300))))

  (it "returns nil when not found"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . [])))
      (let ((result (org-canvas--outcome-search-by-title "Missing" 100)))
        (expect result :to-be nil))))

  (it "returns nil on API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("API Error")))))
        (let ((result (org-canvas--outcome-search-by-title "Any" 100)))
          (expect result :to-be nil))))))

;;;; Stage 3: Push to API (mocked)

(describe "org-canvas--outcome-group-push-to-api (mocked)"
  (it "uses PUT for existing groups"
    (with-test-api
      (let ((data '(:title "Existing" :canvas-id "555")))
        (org-canvas--outcome-group-push-to-api data 1)
        (expect-api-called 'PUT "outcome_groups/555"))))

  (it "uses POST for new groups"
    (with-test-api
      (let ((data '(:title "New Group" :canvas-id nil)))
        (org-canvas--outcome-group-push-to-api data 100)
        (expect-api-called 'POST "outcome_groups/100/subgroups"))))

  (it "retries as POST when PUT returns 404"
    (with-org-canvas-test-config
      (let ((call-count 0)
            (post-called nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ;; First call: PUT that returns 404
                      ((and (eq method 'PUT) (= call-count 1))
                       (signal 'error '("404 Not Found")))
                      ;; Second call: POST succeeds
                      ((eq method 'POST)
                       (setq post-called t)
                       '((id . 888) (title . "Recovered Group")))
                      (t nil)))))
          (let ((data '(:title "Missing Group" :canvas-id "999")))
            (let ((result (org-canvas--outcome-group-push-to-api data 100)))
              (expect post-called :to-be t)
              (expect (alist-get 'id result) :to-equal 888)))))))

  (it "signals non-404 errors"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Bad Request")))))
        (let ((data '(:title "Bad Group" :canvas-id "123")))
          (expect (org-canvas--outcome-group-push-to-api data 100)
                  :to-throw 'error))))))

(describe "org-canvas--outcome-push-to-api (mocked)"
  (it "uses PUT for existing outcomes"
    (with-test-api
      (let ((data '(:title "Existing" :canvas-id "666" :parent-group-id 100)))
        (org-canvas--outcome-push-to-api data)
        (expect-api-called 'PUT "outcomes/666"))))

  (it "uses POST for new outcomes"
    (with-test-api
      (let ((data '(:title "New Outcome" :canvas-id nil :parent-group-id 100
                    :description "Desc" :calculation_method "highest")))
        (org-canvas--outcome-push-to-api data)
        (expect-api-called 'POST "outcome_groups/100/outcomes"))))

  (it "errors when no parent-group-id"
    (let ((data '(:title "Orphan" :canvas-id nil :parent-group-id nil)))
      (expect (org-canvas--outcome-push-to-api data) :to-throw 'error)))

  (it "retries as POST when PUT returns 404"
    (with-org-canvas-test-config
      (let ((call-count 0)
            (post-called nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ;; First call: PUT that returns 404
                      ((and (eq method 'PUT) (= call-count 1))
                       (signal 'error '("404 Not Found")))
                      ;; Second call: POST succeeds
                      ((eq method 'POST)
                       (setq post-called t)
                       '((outcome . ((id . 777) (title . "Recovered")))))
                      (t nil)))))
          (let ((data '(:title "Missing" :canvas-id "999" :parent-group-id 100
                        :description "" :calculation_method "highest")))
            (let ((result (org-canvas--outcome-push-to-api data)))
              (expect post-called :to-be t)))))))

  (it "signals non-404 errors"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Bad Request")))))
        (let ((data '(:title "Bad" :canvas-id "123" :parent-group-id 100
                      :description "" :calculation_method "highest")))
          (expect (org-canvas--outcome-push-to-api data)
                  :to-throw 'error))))))

(describe "org-canvas--outcome-group-create (mocked)"
  (it "posts to subgroups endpoint"
    (with-test-api
      (let ((data '(:title "New Group")))
        (org-canvas--outcome-group-create data 100)
        (expect-api-called 'POST "outcome_groups/100/subgroups"))))

  (it "returns created group"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . ((id . 555) (title . "Created Group")))))
      (let ((data '(:title "Created Group")))
        (let ((result (org-canvas--outcome-group-create data 100)))
          (expect (alist-get 'id result) :to-equal 555)))))

  (it "searches for group on error"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ;; First call: POST fails
                      ((and (eq method 'POST) (= call-count 1))
                       (signal 'error '("Already exists")))
                      ;; Second call: GET to find existing
                      ((eq method 'GET)
                       [((id . 444) (title . "Existing"))])
                      (t nil)))))
          (let ((data '(:title "Existing")))
            (let ((result (org-canvas--outcome-group-create data 100)))
              (expect (alist-get 'id result) :to-equal 444))))))))

(describe "org-canvas--outcome-create (mocked)"
  (it "posts to outcomes endpoint"
    (with-test-api
      (let ((data '(:title "New Outcome" :description "Desc" :calculation_method "highest")))
        (org-canvas--outcome-create data 100)
        (expect-api-called 'POST "outcome_groups/100/outcomes"))))

  (it "extracts outcome from response"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . ((outcome . ((id . 666) (title . "Created")))))))
      (let ((data '(:title "Created" :description "" :calculation_method "highest")))
        (let ((result (org-canvas--outcome-create data 100)))
          (expect (alist-get 'id result) :to-equal 666)))))

  (it "returns response directly if no outcome key"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups" . ((id . 777) (title . "Direct")))))
      (let ((data '(:title "Direct" :description "" :calculation_method "highest")))
        (let ((result (org-canvas--outcome-create data 100)))
          (expect (alist-get 'id result) :to-equal 777)))))

  (it "searches for outcome on error"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ;; First call: POST fails
                      ((and (eq method 'POST) (= call-count 1))
                       (signal 'error '("Already exists")))
                      ;; Second call: GET to find existing
                      ((eq method 'GET)
                       [((outcome . ((id . 333) (title . "Found"))))])
                      (t nil)))))
          (let ((data '(:title "Found" :description "" :calculation_method "highest")))
            (let ((result (org-canvas--outcome-create data 100)))
              (expect (alist-get 'id result) :to-equal 333))))))))

;;;; Stage 4: Finalize

(describe "org-canvas--outcome-group-finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Test Group
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test Group" :pom (point-marker)))
           (response '((id . 77777) (title . "Test Group"))))
       (org-canvas--outcome-group-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "77777"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((id . 66666))))
       (org-canvas--outcome-group-finalize data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))))

  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* No ID Group
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "No ID Group" :pom (point-marker)))
           (response '((error . "something went wrong"))))
       (expect (org-canvas--outcome-group-finalize data response) :to-throw 'error)))))

(describe "org-canvas--outcome-finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Test Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Test Outcome")
     (org-back-to-heading)
     (let ((data (list :title "Test Outcome" :pom (point-marker)))
           (response '((id . 88888) (title . "Test Outcome"))))
       (org-canvas--outcome-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "88888"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Test
:PROPERTIES:
:END:

Content.
"
     (search-forward "Test")
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((id . 55555))))
       (org-canvas--outcome-finalize data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))))

  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** No ID Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "No ID Outcome")
     (org-back-to-heading)
     (let ((data (list :title "No ID Outcome" :pom (point-marker)))
           (response '((error . "something went wrong"))))
       (expect (org-canvas--outcome-finalize data response) :to-throw 'error)))))

;;;; Delete All Outcomes Tests

(describe "org-canvas-delete-all-outcomes (mocked)"
  (it "deletes all outcome groups"
    (let ((temp-file (make-temp-file "outcomes" nil ".org"))
          (org-canvas-outcomes-file nil))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Group 1
:PROPERTIES:
:CANVAS_ID: 1
:END:
** Outcome 1
:PROPERTIES:
:CANVAS_ID: 101
:END:
"))
            (setq org-canvas-outcomes-file temp-file)
            (with-org-canvas-test-config
              (let ((deleted-count 0))
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (_method url &rest _args)
                             (cond
                              ((string-match "root_outcome_group" url)
                               '((id . 1000)))
                              ((string-match "subgroups" url)
                               [((id . 1) (title . "Group 1"))]))))
                          ((symbol-function 'org-canvas--delete-items-queued)
                           (lambda (items _options)
                             (setq deleted-count (length items))
                             (cons (length items) nil))))
                  (org-canvas-delete-all-outcomes)
                  (expect deleted-count :to-equal 1)))))
        (when (file-exists-p temp-file)
          (delete-file temp-file)))))

  (it "snapshots the groups it is about to delete (issue #555)"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas--delete-items-queued)
                     (lambda (_items _options)
                       (cons 1 nil)))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_method url &rest _args)
                       (cond
                        ((string-match "root_outcome_group" url)
                         '((id . 1000)))
                        ((string-match "subgroups" url)
                         ;; A group made in the web UI that Org never held.
                         [((id . 7) (title . "Web-made Group"))])))))
            (let ((org-canvas-outcomes-file "/nonexistent"))
              (org-canvas-delete-all-outcomes)))
          (let ((files (directory-files snapshot-dir t "-outcomes-all\\.json\\'")))
            (expect (length files) :to-equal 1)
            (expect (test-org-canvas-delete--snapshot-titles (car files))
                    :to-equal '("Web-made Group")))))))

  (it "aborts when user cancels"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (expect (org-canvas-delete-all-outcomes) :to-throw 'user-error))))

  (it "continues after delete error"
    (let ((temp-file (make-temp-file "outcomes" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert ""))
            (with-org-canvas-test-config
              (let ((org-canvas-outcomes-file temp-file)
                    (delete-attempts 0))
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (_method url &rest _args)
                             (cond
                              ((string-match "root_outcome_group" url)
                               '((id . 1000)))
                              ((string-match "subgroups" url)
                               [((id . 1) (title . "G1")) ((id . 2) (title . "G2"))]))))
                          ((symbol-function 'org-canvas--delete-items-queued)
                           (lambda (items _options)
                             (setq delete-attempts (length items))
                             (cons (length items) nil))))
                  (org-canvas-delete-all-outcomes)
                  ;; Both should have been attempted
                  (expect delete-attempts :to-equal 2)))))
        (when (file-exists-p temp-file)
          (delete-file temp-file))))))

;;;; Outcome Parse Entry Edge Cases

(describe "org-canvas--outcome-parse-entry edge cases"
  (it "returns nil calculation_int when not specified"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Content.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :calculation_int) :to-be nil))))

  (it "handles empty ratings list"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Just description, no ratings.
"
     (search-forward "Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--outcome-parse-entry)))
       (expect (plist-get data :ratings) :to-equal nil)))))

;;;; Outcome Group Push with Existing ID

(describe "org-canvas--outcome-group-push-to-api update path"
  (it "updates existing group with PUT"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups/555" . ((id . 555) (title . "Updated")))))
      (let ((data '(:title "Existing" :canvas-id "555")))
        (let ((result (org-canvas--outcome-group-push-to-api data 1000)))
          (expect-api-called 'PUT "outcome_groups/555"))))))

;;;; Outcome Push with Recovery

(describe "org-canvas--outcome-push-to-api recovery paths"
  (it "searches for outcome on creation error"
    (with-org-canvas-test-config
      (let ((post-tried nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (cond
                      ;; POST fails
                      ((eq method 'POST)
                       (setq post-tried t)
                       (signal 'error '("Already exists")))
                      ;; The search before the create (issue #179) finds
                      ;; nothing; the one after the failed POST finds it
                      ((and (eq method 'GET) post-tried)
                       [((outcome . ((id . 888) (title . "Found"))))])
                      ((eq method 'GET) [])
                      (t nil)))))
          (let ((data (list :title "Found" :canvas-id nil :parent-group-id 100
                            :description "" :calculation_method "highest")))
            (let ((result (org-canvas--outcome-push-to-api data)))
              (expect post-tried :to-be t)
              (expect (alist-get 'id result) :to-equal 888))))))))

;;;; Outcome Build Payload - calculation methods

(describe "org-canvas--outcome-build-payload calculation methods"
  (it "includes calculation_int for n_mastery"
    (let* ((data '(:title "Test" :description "" :calculation_method "n_mastery" :calculation_int 3))
           (payload (org-canvas--outcome-build-payload data)))
      (expect (alist-get 'calculation_int payload) :to-equal 3)))

  (it "leaves calculation_int out beside highest and latest, with a warning (issue #760)"
    (dolist (method '("highest" "latest"))
      (let ((logged nil))
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_ fmt &rest args) (push (apply #'format fmt args) logged))))
          (let ((payload (org-canvas--outcome-build-payload
                          (list :title "Test" :calculation_method method
                                :calculation_int 65))))
            (expect (alist-get 'calculation_method payload) :to-equal method)
            (expect (assoc 'calculation_int payload) :to-be nil)))
        (expect logged :to-equal
                '("[Outcome] 'Test': CALCULATION_INT is not sent, only decaying_average and n_mastery use it")))))

  (it "excludes calculation_int for unsupported methods"
    (let* ((data '(:title "Test" :description "" :calculation_method "average" :calculation_int 5))
           (payload (org-canvas--outcome-build-payload data)))
      ;; "average" not in supported list
      (expect (assoc 'calculation_int payload) :to-be nil))))

;;;; Outcome Group Finalize Edge Case

(describe "org-canvas--outcome-group-finalize without ID"
  (it "signals error when response lacks ID"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Group" :pom (point-marker)))
           (response '((error . "failed"))))
       (expect (org-canvas--outcome-group-finalize data response)
               :to-throw 'error)))))

;;;; Outcome Create - Response Handling

(describe "org-canvas--outcome-create response handling"
  (it "extracts outcome from nested response"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("outcome_groups/100/outcomes" . ((outcome . ((id . 123) (title . "Nested")))))))
      (let ((data '(:title "Nested" :description "" :calculation_method "highest")))
        (let ((result (org-canvas--outcome-create data 100)))
          (expect (alist-get 'id result) :to-equal 123))))))

;;;; Sync Outcomes Integration Tests

(describe "org-canvas-sync-outcomes integration (mocked)"
  (it "syncs groups and outcomes successfully"
    (let ((temp-file (make-temp-file "outcomes" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Communication Skills
:PROPERTIES:
:END:
** Written Communication
:PROPERTIES:
:END:

Students will write clearly.

- [4] Exceeds
- [3] Meets
"))
            (let ((org-canvas-outcomes-file temp-file)
                  (group-post-count 0)
                  (outcome-post-count 0))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'org-canvas-api-request)
                             (lambda (method url &rest _args)
                               (cond
                                ;; Root group
                                ((string-match "root_outcome_group" url)
                                 '((id . 1000)))
                                ;; POST group
                                ((and (eq method 'POST) (string-match "subgroups" url))
                                 (setq group-post-count (1+ group-post-count))
                                 '((id . 2000) (title . "Communication Skills")))
                                ;; POST outcome
                                ((and (eq method 'POST) (string-match "outcomes" url))
                                 (setq outcome-post-count (1+ outcome-post-count))
                                 '((outcome . ((id . 3000) (title . "Written Communication")))))
                                ;; PUT for existing
                                ((eq method 'PUT)
                                 '((id . 2000)))
                                (t '((id . 1)))))))
                    (org-canvas-sync-outcomes)
                    (expect group-post-count :to-equal 1)
                    (expect outcome-post-count :to-equal 1)
                    ;; Verify CANVAS_IDs were saved
                    (with-current-buffer (find-file-noselect temp-file)
                      (goto-char (point-min))
                      (re-search-forward "^\\*+ ")
                      (org-back-to-heading t)
                      (expect (org-entry-get (point) "CANVAS_ID") :to-equal "2000")))))))
        (when (file-exists-p temp-file) (delete-file temp-file)))))

  (it "posts an outcome create body reflecting the org input"
    (let ((temp-dir (make-temp-file "outcomes-test" t)))
      (unwind-protect
          (let ((org-file (expand-file-name "outcomes.org" temp-dir)))
            (with-temp-file org-file
              (insert "* Communication Skills
:PROPERTIES:
:END:
** Written Communication
:PROPERTIES:
:CALCULATION_METHOD: decaying_average
:CALCULATION_INT: 65
:MASTERY_POINTS: 3
:END:

Students will write clearly.

- [4] Exceeds
- [3] Meets
"))
            (let ((org-canvas-outcomes-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (with-mock-api
                  (setq test-org-canvas-api-responses
                        '(("root_outcome_group" . ((id . 1000)))))
                  (org-canvas-sync-outcomes)
                  (let ((body (test-org-canvas-api-call-data
                               'POST "outcome_groups/.*/outcomes")))
                    ;; The outcome CREATE body is an alist built from the org input;
                    ;; assert property -> API-key mapping is correct.
                    (expect (listp body) :to-be t)
                    (expect (alist-get 'title body)
                            :to-equal "Written Communication")
                    (expect (alist-get 'description body)
                            :to-match "write clearly")
                    (expect (alist-get 'calculation_method body)
                            :to-equal "decaying_average")
                    (expect (alist-get 'calculation_int body) :to-equal 65)
                    (expect (alist-get 'mastery_points body) :to-equal 3)
                    (expect (length (alist-get 'ratings body))
                            :to-equal 2))))))
        (delete-directory temp-dir t))))

  (it "errors when file not found"
    (let ((org-canvas-outcomes-file "/nonexistent/outcomes.org"))
      (with-sync-test-env
        (expect (org-canvas-sync-outcomes) :to-throw 'error))))

  (it "errors when root group not found"
    (let ((temp-file (make-temp-file "outcomes" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Group\n"))
            (let ((org-canvas-outcomes-file temp-file))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'org-canvas-api-request)
                             (lambda (_method url &rest _args)
                               (when (string-match "root_outcome_group" url)
                                 '((name . "Root") (id . nil))))))
                    (expect (org-canvas-sync-outcomes) :to-throw 'error))))))
        (when (file-exists-p temp-file) (delete-file temp-file)))))

  (it "continues when group sync fails but processes outcomes"
    (let ((temp-file (make-temp-file "outcomes" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Outcome
:PROPERTIES:
:END:

Content.

- [4] Good
"))
            (let ((org-canvas-outcomes-file temp-file)
                  (outcome-count 0))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'org-canvas-api-request)
                             (lambda (method url &rest _args)
                               (cond
                                ((string-match "root_outcome_group" url) '((id . 1000)))
                                ;; Group PUT fails
                                ((and (eq method 'PUT) (string-match "outcome_groups/100$" url))
                                 (signal 'error '("Group update failed")))
                                ;; Outcome POST succeeds
                                ((and (eq method 'POST) (string-match "outcomes" url))
                                 (setq outcome-count (1+ outcome-count))
                                 '((outcome . ((id . 500)))))
                                (t '((id . 1)))))))
                    (org-canvas-sync-outcomes)
                    (expect outcome-count :to-equal 1))))))
        (when (file-exists-p temp-file) (delete-file temp-file))))))

;;;; Outcome Group Create Recovery

(describe "org-canvas--outcome-group-create recovery"
  (it "signals error when POST fails and search fails"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (cond
                    ((eq method 'POST)
                     (signal 'error '("Server error")))
                    ((eq method 'GET)
                     ;; Return empty results - no match
                     [((id . 1) (title . "Other Group"))])
                    (t nil)))))
        (let ((data '(:title "Lost Group")))
          (expect (org-canvas--outcome-group-create data 100)
                  :to-throw 'error))))))

;;;; Outcome Create Recovery

(describe "org-canvas--outcome-create recovery"
  (it "signals error when POST and search both fail"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (cond
                    ((eq method 'POST)
                     (signal 'error '("Server error")))
                    ((eq method 'GET)
                     ;; Return empty results
                     [])
                    (t nil)))))
        (let ((data '(:title "Lost Outcome" :description "" :calculation_method "highest")))
          (expect (org-canvas--outcome-create data 100)
                  :to-throw 'error))))))

;;;; Delete All Outcomes Cleanup

(describe "org-canvas-delete-all-outcomes cleanup paths"
  (it "cleans all CANVAS_ID properties from outcomes file"
    (let ((temp-file (make-temp-file "outcomes" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Group 1
:PROPERTIES:
:CANVAS_ID: 100
:LAST_SYNCED: [2024-01-01 Mon]
:END:
** Outcome 1
:PROPERTIES:
:CANVAS_ID: 200
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"))
            (let ((org-canvas-outcomes-file temp-file))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                            ((symbol-function 'org-canvas-api-request)
                             (lambda (method url &rest _args)
                               (cond
                                ((string-match "root_outcome_group" url) '((id . 1000)))
                                ((and (eq method 'GET) (string-match "subgroups" url))
                                 [((id . 100) (title . "Group 1"))])
                                ((eq method 'DELETE) nil)
                                (t nil)))))
                    (org-canvas-delete-all-outcomes)
                    ;; Both group and outcome CANVAS_IDs should be cleared
                    (with-current-buffer (find-file-noselect temp-file)
                      (goto-char (point-min))
                      (org-back-to-heading)
                      (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)))))))
        (when (file-exists-p temp-file) (delete-file temp-file)))))

  (it "keeps the stamps of the root group and the outcome linked into it (#767)"
    (with-test-course
        (dir :files '(("outcomes.org"
                       "* Course\n:PROPERTIES:\n:CANVAS_ID: 1000\n:END:\n** Linked\n:PROPERTIES:\n:CANVAS_ID: 201\n:END:\n* Group 1\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n** Gone\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n")))
      (with-sync-test-env
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (cond ((string-match "root_outcome_group" url) '((id . 1000)))
                           ((and (eq method 'GET) (string-match "subgroups" url))
                            [((id . 100) (title . "Group 1"))])))))
          (org-canvas-delete-all-outcomes)
          (with-current-buffer (find-file-noselect org-canvas-outcomes-file)
            (expect (org-map-entries (lambda () (org-entry-get nil "CANVAS_ID")) nil 'file)
                    :to-equal '("1000" "201" nil nil)))))))

  (it "handles no subgroups"
    (with-org-canvas-test-config
      (with-sync-test-env
        (let ((requests nil))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (push (list method url) requests)
                       (cond
                        ((string-match "root_outcome_group" url) '((id . 1000)))
                        (t [])))))
            ;; Should not error with empty subgroups
            (let ((org-canvas-outcomes-file "/nonexistent.org"))
              (org-canvas-delete-all-outcomes))
            ;; No subgroups came back: nothing was asked of the delete API
            (expect (cl-some (lambda (call) (eq (car call) 'DELETE)) requests)
                    :to-be nil)))))))

;;;; Outcome Group Push Timeout Recovery

(describe "org-canvas--outcome-group-push-to-api timeout recovery"
  (it "recovers from POST timeout when group exists"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ;; POST fails with generic error
                      ((and (eq method 'POST) (= call-count 1))
                       (signal 'error '("Request timed out")))
                      ;; GET search finds the group
                      ((eq method 'GET)
                       [((id . 444) (title . "Recovered Group"))])
                      (t nil)))))
          (let ((data '(:title "Recovered Group" :canvas-id nil)))
            (let ((result (org-canvas--outcome-group-create data 100)))
              (expect (alist-get 'id result) :to-equal 444))))))))

;;;; Coverage Gap Tests

(describe "org-canvas-sync-outcomes Phase 2 failure"
  (it "handles individual outcome push failure and continues"
    (let ((temp-file (make-temp-file "outcomes-" nil ".org"))
          (push-count 0))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Outcome Group
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Outcome A
:PROPERTIES:
:MASTERY_POINTS: 3
:CALCULATION_METHOD: highest
:END:

Description A.

- [4] Excellent
- [3] Good
- [2] Fair
- [1] Poor

** Outcome B
:PROPERTIES:
:MASTERY_POINTS: 3
:CALCULATION_METHOD: highest
:END:

Description B.

- [4] Excellent
- [3] Good
- [2] Fair
- [1] Poor
"))
            (let ((org-canvas-outcomes-file temp-file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request)
                           (lambda (_method _url &rest _args)
                             '((id . 1000) (title . "Root"))))
                          ((symbol-function 'org-canvas--outcome-get-root-group-id)
                           (lambda () 1000))
                          ((symbol-function 'org-canvas--outcome-group-parse-entry)
                           (lambda () '(:title "Group" :canvas-id "100" :pom 1)))
                          ((symbol-function 'org-canvas--outcome-group-push-to-api)
                           (lambda (_d _r &optional _ctx) '((id . 100))))
                          ((symbol-function 'org-canvas--outcome-group-finalize)
                           (lambda (&rest _) nil))
                          ((symbol-function 'org-canvas--outcome-push-to-api)
                           (lambda (_data &optional _ctx)
                             (setq push-count (1+ push-count))
                             (when (= push-count 1)
                               (signal 'error '("API error for outcome A")))
                             '((id . 200))))
                          ((symbol-function 'org-canvas--outcome-parse-entry)
                           (lambda () `(:title ,(format "Outcome %d" push-count) :pom ,(point-marker))))
                          ((symbol-function 'org-canvas--outcome-finalize)
                           (lambda (&rest _) nil))
                          ((symbol-function 'display-buffer)
                           (lambda (&rest _) nil)))
                  (org-canvas-sync-outcomes)
                  ;; Both outcomes should be attempted
                  (expect push-count :to-equal 2)))))
        (delete-file temp-file)))))

;;;; Pull Function Tests

(describe "org-canvas--outcome-pull-find-or-create-l2"
  (it "finds existing L2 by CANVAS_ID"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Existing Outcome
:PROPERTIES:
:CANVAS_ID: 200
:END:
"
     (org-back-to-heading)
     (let ((pos (org-canvas--outcome-pull-find-or-create-l2 200 "Existing Outcome")))
       (goto-char pos)
       (expect (org-entry-get pos "CANVAS_ID") :to-equal "200"))))

  (it "creates new L2 when not found"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
"
     (org-back-to-heading)
     (let ((pos (org-canvas--outcome-pull-find-or-create-l2 999 "New Outcome")))
       (goto-char pos)
       (expect (org-get-heading t t t t) :to-equal "New Outcome")))))

(describe "org-canvas--outcome-pull-insert-ratings"
  (it "writes the items the push reads, after a blank line (issue #728)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:END:
"
     (goto-char (point-max))
     (org-canvas--outcome-pull-insert-ratings
      "Has description"
      [((description . "Excellent") (points . 4.0))
       ((description . "Partial") (points . 1.5))
       ((description . "Good") (points . 3))])
     (expect (buffer-string) :not :to-match "Ratings:")
     (expect (buffer-string)
             :to-match "\n\n- \\[4\\] Excellent\n- \\[1.5\\] Partial\n- \\[3\\] Good\n\\'")))

  (it "writes the ratings under an empty description (issue #728)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:END:
"
     (goto-char (point-max))
     (org-canvas--outcome-pull-insert-ratings
      "" [((description . "Good") (points . 3)) ((description . "None"))])
     (expect (buffer-string) :to-match ":END:\n- \\[3\\] Good\n- \\[0\\] None\n\\'")))

  (it "does nothing for nil description"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:END:
"
     (let ((before (buffer-string)))
       (goto-char (point-max))
       (org-canvas--outcome-pull-insert-ratings
        nil [((description . "Good") (points . 3))])
       (expect (buffer-string) :to-equal before))))

  (it "does nothing without ratings"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:END:
"
     (let ((before (buffer-string)))
       (goto-char (point-max))
       (org-canvas--outcome-pull-insert-ratings "Has description" [])
       (expect (buffer-string) :to-equal before)))))

(describe "org-canvas--outcome-pull-process-group"
  (it "fetches and inserts outcomes"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                (lambda (_method _url &optional _params)
                  '(((outcome . ((id . 201) (title . "Outcome A")
                                 (description . "Desc A")
                                 (ratings . [((description . "Good") (points . 3))])))))))
               ((symbol-function 'org-canvas--html-to-org)
                (lambda (html) html)))
       (let ((count (org-canvas--outcome-pull-process-group 100)))
         (expect count :to-equal 1)
         (expect (buffer-string) :to-match "Outcome A")))))

  (it "records a refusal as a skip, not a silent zero (issue #623)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-summary-reset)
     (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                (lambda (_method _url &optional _params)
                  (signal 'org-canvas-permission-error
                          '("Permission denied (HTTP 403) reading outcomes")))))
       (expect (org-canvas--outcome-pull-process-group 100) :to-equal 0)
       (let ((records (org-canvas--pull-summary-records)))
         (expect (length records) :to-equal 1)
         (expect (plist-get (car records) :kind) :to-equal 'skip)
         (expect (plist-get (car records) :file) :to-equal "outcomes.org")
         (expect (plist-get (car records) :item) :to-equal "100")
         (expect (plist-get (car records) :error)
                 :to-match "Permission denied")))))

  (it "records a failure as an error (issue #623)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-summary-reset)
     (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                (lambda (_method _url &optional _params)
                  (signal 'org-canvas-api-error
                          '("API Request Failed (HTTP 500)")))))
       (expect (org-canvas--outcome-pull-process-group 100) :to-equal 0)
       (let ((records (org-canvas--pull-summary-records)))
         (expect (length records) :to-equal 1)
         (expect (plist-get (car records) :kind) :to-equal 'error)
         (expect (plist-get (car records) :item) :to-equal "100")
         (expect (plist-get (car records) :error)
                 :to-match "HTTP 500")))))

  (it "keeps the outcomes written before a failure in its count (issue #623)"
    (with-temp-org-buffer
     "* Group
:PROPERTIES:
:CANVAS_ID: 100
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-summary-reset)
     (let ((inserted 0))
       (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                  (lambda (_method _url &optional _params)
                    '(((outcome . ((id . 201) (title . "Outcome A"))))
                      ((outcome . ((id . 202) (title . "Outcome B")))))))
                 ((symbol-function 'org-canvas-org-save-sync-state)
                  (lambda (&rest _) (cl-incf inserted)))
                 ((symbol-function 'org-canvas--pull-insert-body)
                  (lambda (&rest _)
                    (when (= inserted 2)
                      (signal 'error '("buffer edit failed"))))))
         (expect (org-canvas--outcome-pull-process-group 100) :to-equal 1))))))

(describe "org-canvas-pull-outcomes"
  (it "creates groups and outcomes"
    (let* ((temp-dir (make-temp-file "pull-outcomes-test" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-outcomes-file outcomes-file))
            (with-org-canvas-test-config
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method url &optional _params)
                             (cond
                              ((string-match "outcome_groups$" url)
                               '(((id . 10) (title . "Critical Thinking"))))
                              ((string-match "outcomes$" url)
                               '(((outcome . ((id . 201) (title . "Analyze")
                                              (description . "<p>Desc</p>")
                                              (ratings . []))))))
                              (t '()))))
                          ((symbol-function 'org-canvas--html-to-org)
                           (lambda (html) (replace-regexp-in-string "<[^>]+>" "" html))))
                  (org-canvas-pull-outcomes)
                  (with-current-buffer (find-file-noselect outcomes-file)
                    (expect (buffer-string) :to-match "Critical Thinking")
                    (expect (buffer-string) :to-match "Analyze"))))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "creates file when it does not exist"
    (let* ((temp-dir (make-temp-file "pull-outcomes-test" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-outcomes-file outcomes-file))
            (with-org-canvas-test-config
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params) '()))
                          ((symbol-function 'org-canvas--html-to-org)
                           (lambda (html) html)))
                  (org-canvas-pull-outcomes)
                  (expect (file-exists-p outcomes-file) :to-be-truthy)))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas-pull-outcomes progress"
  (it "shows per-group progress in echo area"
    (let* ((temp-dir (make-temp-file "pull-outcomes-progress" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-outcomes-file outcomes-file))
            (with-org-canvas-test-config
              (with-sync-test-env
                (with-temp-file outcomes-file (insert ""))
                (spy-on 'message)
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((id . 10) (title . "Group A"))
                               ((id . 20) (title . "Group B")))))
                          ((symbol-function 'org-canvas--outcome-pull-process-group)
                           (lambda (_gid) 0))
                          ((symbol-function 'org-canvas--html-to-org)
                           (lambda (html) html)))
                  (org-canvas-pull-outcomes)
                  (expect 'message :to-have-been-called-with
                          "Outcomes [%d/%d] Pulling group '%s'..." 1 2 "Group A")
                  (expect 'message :to-have-been-called-with
                          "Outcomes [%d/%d] Pulling group '%s'..." 2 2 "Group B")))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas-pull-outcomes empty file"
  (it "writes self-doc header when no outcome groups exist"
    (let* ((temp-dir (make-temp-file "pull-outcomes-empty" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file (insert "stale content\n"))
            (let ((org-canvas-outcomes-file outcomes-file))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                             (lambda (_method _url &optional _params) '())))
                    (org-canvas-pull-outcomes)
                    (with-temp-buffer
                      (insert-file-contents outcomes-file)
                      (let ((s (buffer-string)))
                        (expect s :not :to-match "stale content")
                        (expect s :to-match "^#\\+TITLE: Outcomes$")
                        (expect s :to-match "^# Canvas returned 0 items"))))))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; Twin adoption before a create (issue #179)

(describe "outcome twin adoption (issue #179)"
  (defmacro test-org-canvas-179-o--with-remote (subgroups outcomes &rest body)
    "Run BODY with the parent's subgroup list answering SUBGROUPS and its
outcome list OUTCOMES.  `requests' collects (METHOD URL); a PUT whose
id is 999 404s, any other PUT answers with its id, a POST with 900."
    (declare (indent 2))
    `(let ((requests nil))
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (method url &rest _)
                    (push (list method url) requests)
                    (cond
                     ((and (eq method 'GET) (string-match-p "/subgroups$" url)) ,subgroups)
                     ((eq method 'GET) ,outcomes)
                     ((and (eq method 'PUT) (string-match-p "/999$" url))
                      (signal 'error '("404 Not Found")))
                     ((and (eq method 'PUT) (string-match "/\\([0-9]+\\)$" url))
                      `((id . ,(string-to-number (match-string 1 url)))))
                     (t '((id . 900)))))))
         ,@body)))

  (defun test-org-canvas-179-o--request (requests method pattern)
    "Return the request in REQUESTS of METHOD whose URL matches PATTERN."
    (cl-find-if (lambda (r) (and (eq (car r) method)
                                 (string-match-p pattern (cadr r))))
                requests))

  (it "adopts the group of its title under the parent: PUT, not POST"
    (with-org-canvas-test-config
      (test-org-canvas-179-o--with-remote [((id . 5) (title . "Skills"))] []
        (let ((data (list :title "Skills" :canvas-id nil)))
          (org-canvas--outcome-group-push-to-api data 100)
          (expect (plist-get data :canvas-id) :to-equal "5")
          (expect (test-org-canvas-179-o--request requests 'PUT "outcome_groups/5$") :to-be-truthy)
          (expect (test-org-canvas-179-o--request requests 'POST ".") :to-be nil)))))

  (it "leaves Canvas's description alone when the adopting heading has no text"
    (with-org-canvas-test-config
      (let ((sent nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest args)
                     (if (eq method 'GET)
                         [((outcome . ((id . 8) (title . "Writing")
                                       (description . "<p>Theirs</p>"))))]
                       (push (cons method (plist-get args :data)) sent)
                       '((id . 8))))))
          (org-canvas--outcome-push-to-api
           (list :title "Writing" :canvas-id nil :parent-group-id 100 :description ""))
          (org-canvas--outcome-push-to-api
           (list :title "Writing" :canvas-id "8" :parent-group-id 100
                 :description "<p>Mine</p>")))
        (expect (mapcar #'car sent) :to-equal '(PUT PUT))
        (expect (assq 'description (cdr (nth 1 sent))) :to-be nil)
        (expect (alist-get 'description (cdr (nth 0 sent))) :to-equal "<p>Mine</p>"))))

  (it "adopts the outcome of its title in its group"
    (with-org-canvas-test-config
      (test-org-canvas-179-o--with-remote [] [((outcome . ((id . 8) (title . "Writing"))))]
        (let ((data (list :title "Writing" :canvas-id nil :parent-group-id 100
                          :description "" :calculation_method "highest")))
          (org-canvas--outcome-push-to-api data)
          (expect (plist-get data :canvas-id) :to-equal "8")
          (expect (test-org-canvas-179-o--request requests 'PUT "outcomes/8$") :to-be-truthy)
          (expect (test-org-canvas-179-o--request requests 'POST ".") :to-be nil)))))

  (it "creates when the parent holds nothing of the title"
    (with-org-canvas-test-config
      (test-org-canvas-179-o--with-remote [((id . 5) (title . "Other"))] []
        (let ((data (list :title "Skills" :canvas-id nil)))
          (org-canvas--outcome-group-push-to-api data 100)
          (expect (test-org-canvas-179-o--request requests 'POST "outcome_groups/100/subgroups$")
                  :to-be-truthy)))))

  (it "creates without searching under the create strategy"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'create))
        (test-org-canvas-179-o--with-remote [((id . 5) (title . "Skills"))] []
          (let ((data (list :title "Skills" :canvas-id nil)))
            (org-canvas--outcome-group-push-to-api data 100)
            (expect (test-org-canvas-179-o--request requests 'GET ".") :to-be nil)
            (expect (test-org-canvas-179-o--request requests 'POST ".") :to-be-truthy))))))

  (it "updates the title's twin when the stamped id is gone"
    (with-org-canvas-test-config
      (test-org-canvas-179-o--with-remote [((id . 5) (title . "Skills"))] []
        (let* ((org-canvas-duplicate-title-strategy 'adopt)
               (data (list :title "Skills" :canvas-id "999"))
               (result (org-canvas--outcome-group-push-to-api data 100)))
          (expect (alist-get 'id result) :to-equal 5)
          (expect (test-org-canvas-179-o--request requests 'PUT "outcome_groups/5$") :to-be-truthy)
          (expect (test-org-canvas-179-o--request requests 'POST ".") :to-be nil)))))

  (defconst test-org-canvas-179-o--file
    "* Skills
:PROPERTIES:
:CANVAS_ID: 5
:END:
* Skills
** Writing
"
    "Two groups of one title, the first on Canvas.")

  (defun test-org-canvas-179-o--second (id)
    "Return the data of the second group of the current buffer, under ID."
    (goto-char (point-max))
    (re-search-backward "^\\* Skills")
    (list :title "Skills" :canvas-id id :pom (point-marker)))

  (it "never takes the group another heading owns, stamped or not"
    (with-org-canvas-test-config
      (with-temp-org-buffer test-org-canvas-179-o--file
        (test-org-canvas-179-o--with-remote [((id . 5) (title . "Skills"))] []
          (let ((org-canvas-duplicate-title-strategy 'adopt)
                (ctx (org-canvas--sync-make-ctx)))
            ;; Its own is gone: it is made again.
            (org-canvas--outcome-group-push-to-api
             (test-org-canvas-179-o--second "999") 100 ctx)
            (expect (test-org-canvas-179-o--request requests 'POST ".") :to-be-truthy)
            (expect (test-org-canvas-179-o--request requests 'PUT "/5$") :to-be nil)
            (expect (org-canvas--ctx-get ctx :recreated) :to-be t)
            ;; It never had one: it waits for another name.
            (setq requests nil)
            (expect (org-canvas--outcome-group-push-to-api
                     (test-org-canvas-179-o--second nil) 100 ctx)
                    :to-be 'duplicate)
            (expect (mapcar #'car requests) :not :to-contain 'POST)
            (expect (mapcar #'car requests) :not :to-contain 'PUT))))))

  (it "leaves a lost outcome alone when nobody can say whose the twin is"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Skills\n** Writing\n"
        (test-org-canvas-179-o--with-remote [] [((outcome . ((id . 8) (title . "Writing"))))]
          (let ((org-canvas-duplicate-title-strategy nil))
            (goto-char (point-max))
            (re-search-backward "^\\*\\* Writing")
            (expect (org-canvas--outcome-push-to-api
                     (list :title "Writing" :canvas-id "999" :parent-group-id 100
                           :pom (point-marker)
                           :description "" :calculation_method "highest"))
                    :to-be 'duplicate)
            (expect (length (cl-remove 'GET requests :key #'car)) :to-equal 1))))))

  (it "counts such a group, and such an outcome, as a duplicate in a sync"
    (dolist (case '((org-canvas-sync-outcome-groups "* Skills\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n* Skills\n")
                    (org-canvas-sync-outcomes "* Skills\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n** Writing\n:PROPERTIES:\n:CANVAS_ID: 8\n:END:\n** Writing\n")))
      (with-test-course (dir :files (list (cons "outcomes.org" (nth 1 case))))
        (with-org-canvas-test-config
          (with-sync-test-env
            (test-org-canvas-179-o--with-remote
                [((id . 5) (title . "Skills"))] [((outcome . ((id . 8) (title . "Writing"))))]
              (let (counted)
                (cl-letf (((symbol-function 'org-canvas--sync-log-summary)
                           (lambda (_name _file counters)
                             (setq counted (plist-get counters :duplicate))))
                          ((symbol-function 'org-canvas--outcome-get-root-group-id)
                           (lambda (&rest _) 100)))
                  (funcall (car case)))
                (expect counted :to-equal 1))))))))

  (it "creates when the stamped outcome is gone and no twin carries the title"
    (with-org-canvas-test-config
      (test-org-canvas-179-o--with-remote [] []
        (let ((data (list :title "Writing" :canvas-id "999" :parent-group-id 100
                          :description "" :calculation_method "highest")))
          (org-canvas--outcome-push-to-api data)
          (expect (test-org-canvas-179-o--request requests 'POST "outcome_groups/100/outcomes$")
                  :to-be-truthy))))))

(describe "an unchanged outcome pushed at point"
  (it "is not taken for deleted because no group has its id"
    (with-test-course (dir :files '(("outcomes.org" . "* Skills
:PROPERTIES:
:CANVAS_ID: 5
:END:
** Writing
:PROPERTIES:
:CANVAS_ID: 8
:CANVAS_UPDATED_AT: 2026-01-01T00:00:00Z
:END:
")))
      (with-org-canvas-test-config
        (with-sync-test-env
          (with-current-buffer (org-canvas--find-file-noselect
                                (expand-file-name "outcomes.org" dir))
            (let ((said nil) (requests nil))
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _)
                           (push (list method url) requests)
                           (if (string-match-p "outcome_groups/8" url)
                               (signal 'org-canvas-api-error '("not found (HTTP 404)"))
                             '((id . 8) (title . "Writing")))))
                        ((symbol-function 'message)
                         (lambda (format-string &rest args)
                           (when format-string
                             (push (apply #'format format-string args) said)))))
                (goto-char (point-max))
                (re-search-backward "^\\*\\* Writing")
                (org-canvas-sync-outcome-at-point)
                (setq requests nil said nil)
                (org-canvas-sync-outcome-at-point)
                (expect (string-join said "\n") :to-match "unchanged")
                (expect (string-join said "\n") :not :to-match "no longer")
                (expect (cl-find 'PUT requests :key #'car) :to-be nil)))))))))

(describe "outcomes on the sync macro"
  (it "defines a sync per level and a push at point for each"
    (expect (fboundp 'org-canvas-sync-outcome-groups) :to-be t)
    (expect (fboundp 'org-canvas-sync-outcome-group-at-point) :to-be t)
    (expect (fboundp 'org-canvas-sync-outcome-at-point) :to-be t)
    (expect (commandp 'org-canvas-sync-outcome-at-point) :to-be t))

  (it "files a group pushed at point under the root group it fetched first"
    (with-temp-org-buffer "* Communication Skills\n"
      (org-back-to-heading)
      (let ((parents nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil))
                    ((symbol-function 'org-canvas--outcome-get-root-group-id) (lambda () 1000))
                    ((symbol-function 'org-canvas--outcome-group-push-to-api)
                     (lambda (_data root &optional _ctx) (push root parents) '((id . 2000))))
                    ((symbol-function 'org-canvas--outcome-group-finalize) (lambda (&rest _) nil)))
            (org-canvas-sync-outcome-group-at-point)))
        (expect parents :to-equal '(1000)))))

  (it "pushes the outcome at point under the group its heading sits in"
    (with-temp-org-buffer
        "* Group\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n** Outcome A\nDescription.\n\n- [4] Excellent\n- [1] Poor\n"
      (re-search-forward "^\\*\\* Outcome A")
      (org-back-to-heading)
      (let ((pushed nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil))
                    ((symbol-function 'org-canvas--outcome-push-to-api)
                     (lambda (data &optional _ctx) (setq pushed data) '((id . 200))))
                    ((symbol-function 'org-canvas--outcome-finalize) (lambda (&rest _) nil)))
            (org-canvas-sync-outcome-at-point)))
        (expect (plist-get pushed :title) :to-equal "Outcome A")
        (expect (format "%s" (plist-get pushed :parent-group-id)) :to-equal "100")))))

;;;; A Pulled Outcome Pushes Back as Canvas Holds It (issue #728)

(defconst test-outcome-728--root
  '((id . 1) (title . "DS 101") (parent_outcome_group . nil))
  "The course's root outcome group, as the group list answers it.")

(defconst test-outcome-728--groups
  `(,test-outcome-728--root
    ((id . 10) (title . "Communication")
     (parent_outcome_group . ((id . 1) (title . "DS 101")))))
  "The course's outcome groups: the root group and one below it.")

(defconst test-outcome-728--outcomes
  '((10 . (((id . 201) (title . "Written Communication")
            (description . "<p>Students <strong>write</strong> clearly for a technical reader.</p>")
            (calculation_method . "decaying_average") (calculation_int . 65)
            (mastery_points . 3.0) (points_possible . 4.0)
            (ratings . [((description . "Exceeds") (points . 4.0))
                        ((description . "Meets") (points . 3.0))
                        ((description . "Partial") (points . 1.5))
                        ((description . "Does Not Meet") (points . 0.0))]))))
    (1 . (((id . 300) (title . "Data Literacy")
           (description . "")
           (calculation_method . "latest") (calculation_int . nil)
           (mastery_points . 2.0) (points_possible . 3.0)
           (ratings . [((description . "Fluent") (points . 3.0))
                       ((description . "Not Yet") (points . 0.0))])))))
  "Each group's id and the outcomes linked into it, in full style.")

(defun test-outcome-728--canvas (_method url &optional params)
  "Answer a read of URL with PARAMS as Canvas holds the course.
A group's outcome links carry the outcome in full only when PARAMS ask
for `outcome_style' full; otherwise abbreviated, as Canvas answers."
  (cond
   ((string-match-p "outcome_groups\\'" url) test-outcome-728--groups)
   ((string-match "outcome_groups/\\([0-9]+\\)/outcomes\\'" url)
    (let ((full (equal (cdr (assoc "outcome_style" params)) "full")))
      (mapcar (lambda (o)
                `((outcome . ,(if full o
                                (list (assq 'id o) (assq 'title o))))))
              (cdr (assq (string-to-number (match-string 1 url))
                         test-outcome-728--outcomes)))))
   (t nil)))

(defun test-outcome-728--text (html)
  "Return the words of HTML, its tags dropped and its spaces collapsed."
  (string-trim (replace-regexp-in-string
                "[ \t\n]+" " " (replace-regexp-in-string "<[^>]+>" " " html))))

(describe "a pulled outcome pushes back as Canvas holds it (issue #728)"
  (it "sends every outcome's title, description, calculation and ratings unchanged, and never the root group"
    (let* ((dir (make-temp-file "outcomes-728-" t))
           (file (expand-file-name "outcomes.org" dir))
           (sent nil))
      (unwind-protect
          (let ((org-canvas-outcomes-file file))
            (with-org-canvas-test-config
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           #'test-outcome-728--canvas)
                          ((symbol-function 'message) #'ignore))
                  (org-canvas-pull-outcomes))
                (cl-letf (((symbol-function 'org-canvas-api-request)
                           (lambda (method url &rest args)
                             (push (list method url (plist-get args :data)) sent)
                             (cond ((string-match-p "root_outcome_group" url)
                                    test-outcome-728--root)
                                   ((string-match "/\\([0-9]+\\)\\'" url)
                                    `((id . ,(string-to-number (match-string 1 url))))))))
                          ((symbol-function 'org-canvas-api-request-all-pages)
                           #'test-outcome-728--canvas)
                          ((symbol-function 'message) #'ignore))
                  (org-canvas-sync-outcomes))))
            ;; The root group is pulled, marked, and never sent.
            (with-temp-buffer
              (insert-file-contents file)
              (expect (buffer-string)
                      :to-match "^\\* DS 101\n:PROPERTIES:\n\\(?::.*\n\\)*:CANVAS_ROOT_GROUP: true\n"))
            (expect (cl-remove-if-not
                     (lambda (r) (string-match-p "outcome_groups/1\\'" (nth 1 r)))
                     sent)
                    :to-be nil)
            (expect (cl-remove-if-not
                     (lambda (r) (memq (car r) '(POST DELETE))) sent)
                    :to-be nil)
            (dolist (group test-outcome-728--outcomes)
              (dolist (canvas (cdr group))
                (let* ((put (cl-find-if
                             (lambda (r)
                               (and (eq (car r) 'PUT)
                                    (string-match-p
                                     (format "/api/v1/outcomes/%s\\'" (alist-get 'id canvas))
                                     (nth 1 r))))
                             sent))
                       (payload (nth 2 put))
                       (ratings (append (alist-get 'ratings payload) nil)))
                  (expect put :to-be-truthy)
                  (expect (alist-get 'title payload) :to-equal (alist-get 'title canvas))
                  (expect (test-outcome-728--text (or (alist-get 'description payload) ""))
                          :to-equal (test-outcome-728--text (alist-get 'description canvas)))
                  (expect (alist-get 'calculation_method payload)
                          :to-equal (alist-get 'calculation_method canvas))
                  (expect (alist-get 'calculation_int payload)
                          :to-equal (alist-get 'calculation_int canvas))
                  (expect (= (alist-get 'mastery_points payload)
                             (alist-get 'mastery_points canvas))
                          :to-be t)
                  (expect (mapcar (lambda (r) (alist-get 'description r)) ratings)
                          :to-equal (mapcar (lambda (r) (alist-get 'description r))
                                            (alist-get 'ratings canvas)))
                  (expect (cl-every (lambda (mine theirs)
                                      (= (alist-get 'points mine)
                                         (alist-get 'points theirs)))
                                    ratings (alist-get 'ratings canvas))
                          :to-be t)))))
        (let ((buf (find-buffer-visiting file)))
          (when buf
            (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf)))
        (delete-directory dir t)))))

(describe "the root outcome group is never pushed (issue #728)"
  (it "refuses a push at point on the marked heading before any request"
    (with-temp-org-buffer
        "* DS 101\n:PROPERTIES:\n:CANVAS_ID: 1\n:CANVAS_ROOT_GROUP: true\n:END:\n"
      (org-back-to-heading)
      (let ((requests nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'display-buffer) #'ignore)
                    ((symbol-function 'org-canvas--outcome-get-root-group-id)
                     (lambda () 1))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _) (push (list method url) requests))))
            (expect (org-canvas-sync-outcome-group-at-point) :to-throw 'user-error)))
        (expect requests :to-be nil))))

  (it "writes no mark on a group below the root"
    (with-temp-org-buffer
        "* Communication\n:PROPERTIES:\n:CANVAS_ROOT_GROUP: true\n:END:\n"
      (org-back-to-heading)
      (org-canvas--outcome-pull-mark-root
       (point) '((id . 10) (parent_outcome_group . ((id . 1)))))
      (expect (org-entry-get (point) "CANVAS_ROOT_GROUP") :to-be nil))))

(defun test-outcome-736--sync (text &optional dry-run)
  "Sync outcomes.org holding TEXT against a course whose root group is 1000.
DRY-RUN binds `org-canvas--dry-run'.  Return (FILE-TEXT . REQUESTS),
REQUESTS each (METHOD URL), oldest first."
  (let* ((dir (make-temp-file "outcomes-736-" t))
         (file (expand-file-name "outcomes.org" dir))
         (requests nil))
    (with-temp-file file (insert text))
    (unwind-protect
        (let ((org-canvas-outcomes-file file)
              (org-canvas--dry-run dry-run))
          (with-org-canvas-test-config
            (with-sync-test-env
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _)
                           (push (list method url) requests)
                           (cond ((string-match-p "root_outcome_group" url) '((id . 1000)))
                                 ((eq method 'POST)
                                  '((outcome . ((id . 3000) (title . "Reads closely")))))
                                 (t nil))))
                        ((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) nil))
                        ((symbol-function 'message) #'ignore))
                (org-canvas-sync-outcomes))))
          (cons (with-temp-buffer (insert-file-contents file) (buffer-string))
                (nreverse requests)))
      (let ((buf (find-buffer-visiting file)))
        (when buf
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (delete-directory dir t))))

(describe "the groups sync stamps the root group it fetched (issue #736)"
  (it "stamps the marked heading, so an outcome under it is filed there"
    (let* ((result (test-outcome-736--sync
                    (concat "* DS 101\n:PROPERTIES:\n:CANVAS_ROOT_GROUP: true\n:END:\n"
                            "** Reads closely\n\nStudents read closely.\n\n"
                            "* Writing\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n")))
           (text (car result)))
      (expect text :to-match
              "^\\* DS 101\n:PROPERTIES:\n\\(?::.*\n\\)*:CANVAS_ID: 1000\n")
      ;; Only the marked heading takes the root id
      (expect text :to-match "^\\* Writing\n:PROPERTIES:\n:CANVAS_ID: 5\n")
      (expect (cl-count-if (lambda (line) (string-match-p ":CANVAS_ID: 1000" line))
                           (split-string text "\n"))
              :to-equal 1)
      ;; The outcome under it is created in the root group, not refused
      (expect (cdr result) :to-contain
              (list 'POST (org-canvas-api-course-endpoint "outcome_groups/1000/outcomes")))))

  (it "replaces a stale id on the marked heading"
    (let ((text (car (test-outcome-736--sync
                      "* DS 101\n:PROPERTIES:\n:CANVAS_ID: 7\n:CANVAS_ROOT_GROUP: true\n:END:\n"))))
      (expect text :to-match ":CANVAS_ID: 1000\n")
      (expect text :not :to-match ":CANVAS_ID: 7\n")))

  (it "writes nothing under a dry run"
    (let* ((original "* DS 101\n:PROPERTIES:\n:CANVAS_ROOT_GROUP: true\n:END:\n")
           (result (test-outcome-736--sync original t)))
      (expect (car result) :to-equal original)
      (expect (cl-remove-if (lambda (r) (eq (car r) 'GET)) (cdr result)) :to-be nil))))

(describe "the orphan scan, adoption and counts hold outcome groups against group headings (issue #728)"
  :var ((course "* Root\n:PROPERTIES:\n:CANVAS_ID: 1\n:CANVAS_ROOT_GROUP: true\n:END:\n* Week 1\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n** Reads closely\n:PROPERTIES:\n:CANVAS_ID: 900\n:END:\n"))
  (it "selects the group headings for the Outcomes feature"
    (expect (org-canvas--feature-heading-query "Outcomes") :to-equal "LEVEL=1"))

  (it "names only the Canvas group no heading claims"
    (with-test-course (dir :files `(("outcomes.org" . ,course)))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (&rest _)
                     (list '((id . 1) (title . "Root"))
                             '((id . 5) (title . "Week 1")
                               (parent_outcome_group . ((id . 1))))
                             '((id . 6) (title . "Week 2")
                               (parent_outcome_group . ((id . 1)))))))
                  ((symbol-function 'org-canvas--log-info) #'ignore))
          (expect (mapcar (lambda (i) (alist-get 'id i))
                          (org-canvas--find-orphans-for-feature
                           (org-canvas--registry-find-feature "outcomes")))
                  :to-equal '(6)))))))

(describe "an outcome's description is exported to HTML (issue #728)"
  (it "sends Org markup as HTML, never as Org text"
    (with-temp-org-buffer
        "* Group\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n** Outcome\n\nStudents *write* clearly.\n\n- [4] Exceeds\n"
      (search-forward "Outcome")
      (org-back-to-heading)
      (let ((description (plist-get (org-canvas--outcome-parse-entry) :description)))
        (expect description :to-match "<b>write</b>")
        (expect description :not :to-match "\\*write\\*")
        (expect description :not :to-match "Exceeds")))))

;;;; A Re-pull Writes What the First Pull Wrote (issue #403)

(describe "An outcomes re-pull leaves the file as it was (issue #403)"
  (it "writes the same groups, outcomes and ratings on every pull"
    (let ((texts (test-org-canvas-pull-texts
                  'org-canvas-outcomes-file #'org-canvas-pull-outcomes
                  (lambda (_method url &rest _)
                    (cond
                     ((string-match-p "outcome_groups\\'" url)
                      '(((id . 5) (title . "G1")) ((id . 6) (title . "G2"))))
                     ((string-match-p "outcomes\\'" url)
                      '(((outcome (id . 50) (title . "O1") (description . "<p>d</p>")
                                  (ratings . [((description . "ok") (points . 3))])))
                        ((outcome (id . 51) (title . "O2") (description . "")))))))
                  nil 3)))
      (expect (car texts) :to-match "^- \\[3\\] ok$")
      (expect (nth 1 texts) :to-equal (car texts))
      (expect (nth 2 texts) :to-equal (car texts)))))

;;; org-canvas-outcomes-test.el ends here
