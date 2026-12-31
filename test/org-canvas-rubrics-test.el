;;; org-canvas-rubrics-test.el --- Buttercup tests for rubrics  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-rubrics)

;;;; Helpers

(defun test-rubric--criterion (description points &rest rest)
  "Build a criterion plist from DESCRIPTION, POINTS, and REST plist keys.
REST may include :long-description, :outcome-link, :ratings."
  (let ((plist (list :description description :points points
                     :long-description (or (plist-get rest :long-description) "")
                     :outcome-link (plist-get rest :outcome-link)
                     :ratings (plist-get rest :ratings))))
    plist))

;;;; Transform (pure, no buffer)

(describe "org-canvas--rubric-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--rubric-transform-props
                   '(:title-raw "Rubric [1/2]" :canvas-id nil
                     :free-form-raw nil :criteria nil))))
      (expect (plist-get result :title) :to-equal "Rubric")))

  (it "interprets free-form boolean"
    (let ((result (org-canvas--rubric-transform-props
                   '(:title-raw "Test" :canvas-id nil
                     :free-form-raw "true" :criteria nil))))
      (expect (plist-get result :free-form) :to-be t)))

  (it "passes through criteria plist data"
    (let* ((criteria (list (list :description "Analysis" :points 5)))
           (result (org-canvas--rubric-transform-props
                    (list :title-raw "Test" :canvas-id "42"
                          :free-form-raw nil :criteria criteria))))
      (expect (plist-get result :criteria) :to-equal criteria)
      (expect (plist-get result :canvas-id) :to-equal "42"))))

;;;; Points-tag encoding

(describe "org-canvas--rubric-points-tag"
  (it "encodes integer points as Npt"
    (expect (org-canvas--rubric-points-tag 5) :to-equal "5pt")
    (expect (org-canvas--rubric-points-tag 10) :to-equal "10pt"))

  (it "encodes whole-valued floats without decimal"
    (expect (org-canvas--rubric-points-tag 5.0) :to-equal "5pt"))

  (it "encodes fractional points using underscore"
    (expect (org-canvas--rubric-points-tag 3.5) :to-equal "3_5pt")))

(describe "org-canvas--rubric-decode-points-tag"
  (it "decodes integer tag"
    (expect (org-canvas--rubric-decode-points-tag "5pt") :to-equal 5))

  (it "decodes underscore-fractional tag"
    (expect (org-canvas--rubric-decode-points-tag "3_5pt") :to-equal 3.5))

  (it "returns nil for non-pt tags"
    (expect (org-canvas--rubric-decode-points-tag "regular") :to-be nil))

  (it "returns nil for nil tag"
    (expect (org-canvas--rubric-decode-points-tag nil) :to-be nil)))

;;;; Stage 1: Parse Entry (new format)

(describe "org-canvas--rubric-parse-entry"
  (it "extracts rubric title from heading"
    (with-temp-org-buffer
     "* Essay Rubric
:PROPERTIES:
:END:
** Thesis :20pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 20 | |
| No Marks | 0 | |
"
     (org-back-to-heading)
     (let ((data (org-canvas--rubric-parse-entry)))
       (expect (plist-get data :title) :to-equal "Essay Rubric"))))

  (it "errors on empty title"
    (with-temp-org-buffer
     (concat "* " "\n:PROPERTIES:\n:END:\n"
             "** Thesis :20pt:\n"
             "| Rating | Points | Description |\n"
             "|--------+--------+-------------|\n"
             "| Full Marks | 20 | |\n")
     (org-back-to-heading)
     (expect (org-canvas--rubric-parse-entry) :to-throw 'error)))

  (it "extracts canvas-id when present"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:CANVAS_ID: 33333
:END:
** Quality :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"
     (org-back-to-heading)
     (let ((data (org-canvas--rubric-parse-entry)))
       (expect (plist-get data :canvas-id) :to-equal "33333"))))

  (it "returns nil canvas-id for new rubrics"
    (with-temp-org-buffer
     "* New Rubric
:PROPERTIES:
:END:
** Quality :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"
     (org-back-to-heading)
     (let ((data (org-canvas--rubric-parse-entry)))
       (expect (plist-get data :canvas-id) :to-be nil))))

  (it "parses free_form property"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:FREE_FORM_CRITERION_COMMENTS: true
:END:
** Item :5pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 5 | |
"
     (org-back-to-heading)
     (let ((data (org-canvas--rubric-parse-entry)))
       (expect (plist-get data :free-form) :to-be t))))

  (it "extracts criterion description and points from heading"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:END:
** Clarity :25pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 25 | |
| No Marks | 0 | |
** Originality :15pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 15 | |
"
     (org-back-to-heading)
     (let* ((data (org-canvas--rubric-parse-entry))
            (criteria (plist-get data :criteria)))
       (expect (length criteria) :to-equal 2)
       (let ((c0 (nth 0 criteria))
             (c1 (nth 1 criteria)))
         (expect (plist-get c0 :description) :to-equal "Clarity")
         (expect (plist-get c0 :points) :to-equal 25)
         (expect (plist-get c1 :description) :to-equal "Originality")
         (expect (plist-get c1 :points) :to-equal 15)))))

  (it "errors when no criteria found"
    (with-temp-org-buffer
     "* Rubric Without Criteria
:PROPERTIES:
:END:

Just some text, no level-2 children.
"
     (org-back-to-heading)
     (expect (org-canvas--rubric-parse-entry) :to-throw 'error)))

  (it "includes pom in data"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
** Item :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"
     (org-back-to-heading)
     (let ((data (org-canvas--rubric-parse-entry)))
       (expect (plist-get data :pom) :to-be-truthy))))

  (it "extracts ratings from criterion sub-table"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:END:
** Code Quality :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Excellent | 10 | |
| Good | 7 | |
| Poor | 0 | |
"
     (org-back-to-heading)
     (let* ((data (org-canvas--rubric-parse-entry))
            (criteria (plist-get data :criteria))
            (c0 (nth 0 criteria))
            (ratings (plist-get c0 :ratings)))
       (expect (length ratings) :to-equal 3)
       (expect (nth 0 (nth 0 ratings)) :to-equal "Excellent")
       (expect (nth 1 (nth 0 ratings)) :to-equal 10)
       (expect (nth 0 (nth 2 ratings)) :to-equal "Poor"))))

  (it "extracts long description from body before sub-table"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:END:
** Quality :10pt:
This is a longer description of the criterion.
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"
     (org-back-to-heading)
     (let* ((data (org-canvas--rubric-parse-entry))
            (criteria (plist-get data :criteria))
            (c0 (nth 0 criteria)))
       (expect (plist-get c0 :long-description)
               :to-match "longer description"))))

  (it "extracts OUTCOME property as :outcome-link"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:END:
** Quality :10pt:
:PROPERTIES:
:OUTCOME: [[file:outcomes.org::*Python][Python]]
:END:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"
     (org-back-to-heading)
     (let* ((data (org-canvas--rubric-parse-entry))
            (criteria (plist-get data :criteria))
            (c0 (nth 0 criteria)))
       (expect (plist-get c0 :outcome-link)
               :to-match "Python")))))

;;;; Stage 2: Build Payload

(describe "org-canvas--rubric-build-payload"
  (it "wraps in rubric key"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "Crit" 10))))
           (payload (org-canvas--rubric-build-payload data)))
      (expect (gethash "rubric" payload) :to-be-truthy)))

  (it "includes title in payload"
    (let* ((data (list :title "Grading Rubric" :free-form nil
                       :criteria (list (test-rubric--criterion "Item" 5))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload)))
      (expect (gethash "title" rubric) :to-equal "Grading Rubric")))

  (it "sets free_form_criterion_comments"
    (let* ((data (list :title "Test" :free-form t
                       :criteria (list (test-rubric--criterion "Item" 5))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload)))
      (expect (gethash "free_form_criterion_comments" rubric) :to-be t)))

  (it "builds criteria hash"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "Clarity" 20)
                                       (test-rubric--criterion "Structure" 15))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload))
           (criteria (gethash "criteria" rubric)))
      (expect criteria :to-be-truthy)
      (expect (gethash "0" criteria) :to-be-truthy)
      (expect (gethash "1" criteria) :to-be-truthy)))

  (it "includes rubric_association"
    (with-org-canvas-test-config
      (let* ((data (list :title "Test" :free-form nil
                         :criteria (list (test-rubric--criterion "Item" 5))))
             (payload (org-canvas--rubric-build-payload data)))
        (expect (gethash "rubric_association" payload) :to-be-truthy))))

  (it "sets free_form_criterion_comments to :json-false when nil"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "Item" 5))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload)))
      (expect (gethash "free_form_criterion_comments" rubric) :to-equal :json-false)))

  (it "preserves criterion order"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "First" 10)
                                       (test-rubric--criterion "Second" 20)
                                       (test-rubric--criterion "Third" 30))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload))
           (criteria (gethash "criteria" rubric)))
      (expect (gethash "description" (gethash "0" criteria)) :to-equal "First")
      (expect (gethash "description" (gethash "1" criteria)) :to-equal "Second")
      (expect (gethash "description" (gethash "2" criteria)) :to-equal "Third")
      (expect (gethash "3" criteria) :to-be nil)))

  (it "builds default Full Marks/No Marks ratings when no ratings list"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "Quality" 25))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload))
           (criteria (gethash "criteria" rubric))
           (crit0 (gethash "0" criteria))
           (ratings (gethash "ratings" crit0)))
      (expect ratings :to-be-truthy)
      (let ((r1 (gethash "0" ratings))
            (r2 (gethash "1" ratings)))
        (expect (gethash "description" r1) :to-equal "Full Marks")
        (expect (gethash "points" r1) :to-equal 25)
        (expect (gethash "description" r2) :to-equal "No Marks")
        (expect (gethash "points" r2) :to-equal 0)))))

;;;; Stage 3: Push to API (mocked)

(describe "org-canvas--rubric-push-to-api (mocked)"
  (it "uses POST to create rubric"
    (with-test-api
      (let ((data '(:title "New Rubric"))
            (payload (make-hash-table)))
        (org-canvas--rubric-push-to-api data payload)
        (expect-api-called 'POST "rubrics"))))

  (it "updates a known rubric in place, without deleting anything (issue #123)"
    (with-test-api
      (let ((data '(:title "Existing Rubric" :canvas-id "133477"))
            (payload (make-hash-table))
            (org-canvas-detect-conflicts nil))
        (org-canvas--rubric-push-to-api data payload)
        (expect-api-called 'PUT "rubrics/133477")
        (expect (test-org-canvas-api-called-p 'DELETE "rubrics/133477")
                :to-be nil))))

  (it "does not delete a rubric Canvas already holds under the same title"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("rubrics$" . [((id . 555) (title . "Duplicate Rubric"))])))
      ;; No :pom, so the duplicate guard stays out of it; what matters
      ;; is that nothing is destroyed on the way to the create.
      (let ((data '(:title "Duplicate Rubric"))
            (payload (make-hash-table)))
        (org-canvas--rubric-push-to-api data payload)
        (expect (test-org-canvas-api-called-p 'DELETE "rubrics/555")
                :to-be nil)
        (expect-api-called 'POST "rubrics"))))

  (it "retries a stale id as a create"
    (with-org-canvas-test-config
      (let ((methods nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (push (cons method url) methods)
                     (cond
                      ((eq method 'PUT) (signal 'error '("HTTP 404 Not Found")))
                      (t '((id . 138234) (title . "Gone Rubric")))))))
          (let ((data '(:title "Gone Rubric" :canvas-id "133477"))
                (payload (make-hash-table))
                (org-canvas-detect-conflicts nil))
            (expect (alist-get 'id (org-canvas--rubric-push-to-api data payload))
                    :to-equal 138234)
            (expect (cl-find 'DELETE methods :key #'car) :to-be nil))))))

  (it "recovers from timeout by searching for created rubric"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (cond
                    ((eq method 'POST)
                     (signal 'error '("Timeout waiting for response")))
                    ((eq method 'GET)
                     [((id . 999) (title . "Timeout Rubric"))])
                    (t nil)))))
        (let ((data '(:title "Timeout Rubric"))
              (payload (make-hash-table)))
          (let ((result (org-canvas--rubric-push-to-api data payload)))
            (expect (alist-get 'id result) :to-equal 999))))))

  (it "signals non-timeout errors"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (cond
                    ((eq method 'POST)
                     (signal 'error '("Bad Request: Invalid rubric")))
                    (t nil)))))
        (let ((data '(:title "Bad Rubric"))
              (payload (make-hash-table)))
          (expect (org-canvas--rubric-push-to-api data payload)
                  :to-throw 'error)))))

  (it "signals error when timeout recovery finds no rubric"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (cond
                    ((eq method 'POST)
                     (signal 'error '("Timeout waiting for response")))
                    (t nil)))))
        (let ((data '(:title "Lost Rubric"))
              (payload (make-hash-table)))
          (expect (org-canvas--rubric-push-to-api data payload)
                  :to-throw 'error)))))

  (it "sends a CREATE body reflecting the org rubric title and criteria"
    (let ((temp-dir (make-temp-file "rubrics-test" t)))
      (unwind-protect
          (let ((org-file (expand-file-name "rubrics.org" temp-dir)))
            (with-temp-file org-file
              (insert "* Essay Rubric
:PROPERTIES:
:END:
** Thesis :20pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 20 | |
| No Marks | 0 | |
** Clarity :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
| No Marks | 0 | |
"))
            (let ((org-canvas-rubrics-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (with-mock-api
                  (org-canvas-sync-rubrics)
                  (let* ((body (test-org-canvas-api-call-data 'POST "rubrics"))
                         (rubric (gethash "rubric" body)))
                    ;; Top-level payload is wrapped under "rubric"
                    (expect rubric :to-be-truthy)
                    (expect (gethash "title" rubric) :to-equal "Essay Rubric")
                    (let ((criteria-hash (gethash "criteria" rubric)))
                      (expect (hash-table-count criteria-hash) :to-equal 2)
                      (expect (gethash "description" (gethash "0" criteria-hash))
                              :to-equal "Thesis")
                      (expect (gethash "points" (gethash "0" criteria-hash))
                              :to-equal 20)
                      (expect (gethash "description" (gethash "1" criteria-hash))
                              :to-equal "Clarity")
                      (expect (gethash "points" (gethash "1" criteria-hash))
                              :to-equal 10))
                    ;; rubric_association carries the course id
                    (expect (gethash "association_id"
                                     (gethash "rubric_association" body))
                            :to-equal "99999"))))))
        (delete-directory temp-dir t)))))

;;;; Criterion ids and multi-assignment updates (issues #255, #256)

(defconst test-rubric--live
  '((id . 138462) (title . "Closer Rubric") (points_possible . 5)
    (data . [((id . "_100") (description . "Thesis") (points . 3)
              (ratings . [((id . "_101") (description . "Full Marks") (points . 3))
                          ((id . "_102") (description . "Partial") (points . 2))
                          ((id . "_103") (description . "No Marks") (points . 0))]))
             ((id . "_200") (description . "Clarity") (points . 2)
              (ratings . [((id . "_201") (description . "Full Marks") (points . 2))
                          ((id . "_202") (description . "No Marks") (points . 0))]))])
    (associations . [((id . 900) (rubric_id . 138462) (association_type . "Course")
                      (association_id . 297530) (purpose . "bookmark"))
                     ((id . 901) (rubric_id . 138462) (association_type . "Assignment")
                      (association_id . 5001) (title . "Closer 1") (purpose . "grading")
                      (use_for_grading . t) (hide_score_total . :json-false))
                     ((id . 902) (rubric_id . 138462) (association_type . "Assignment")
                      (association_id . 5002) (title . "Closer 2") (purpose . "grading")
                      (use_for_grading . t) (hide_points . t))
                     ((id . 903) (rubric_id . 138462) (association_type . "Assignment")
                      (association_id . 5003) (purpose . "grading")
                      (use_for_grading . :json-false))]))
  "A rubric as Canvas returns it with include[]=associations.")

(defconst test-rubric--closer-org
  "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Thesis :3pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
| Partial | 2 | |
| No Marks | 0 | |
** Clarity :2pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 2 | |
| No Marks | 0 | |
"
  "The rubric of `test-rubric--live' as rubrics.org holds it before the first stamp.")

(defun test-rubric--payload-for (org)
  "Parse ORG at its first heading and return (DATA . PAYLOAD)."
  (with-temp-org-buffer org
    (org-back-to-heading)
    (let ((data (org-canvas--rubric-parse-entry)))
      (cons data (org-canvas--rubric-build-payload data)))))

(defun test-rubric--criterion-hash (payload n)
  "Return criterion N of PAYLOAD's rubric."
  (gethash (format "%d" n) (gethash "criteria" (gethash "rubric" payload))))

(defun test-rubric--rating-id (crit n)
  "Return the id pinned on rating N of criterion hash CRIT."
  (gethash "id" (gethash (format "%d" n) (gethash "ratings" crit))))

(describe "org-canvas--rubric-parse-entry criterion ids (issue #256)"
  (it "reads CANVAS_CRITERION_ID and leaves a marker on each criterion"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
** Thesis :3pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _100
:END:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
** Clarity :2pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 2 | |
"
     (org-back-to-heading)
     (let ((criteria (plist-get (org-canvas--rubric-parse-entry) :criteria)))
       (expect (plist-get (nth 0 criteria) :canvas-criterion-id) :to-equal "_100")
       (expect (plist-get (nth 1 criteria) :canvas-criterion-id) :to-be nil)
       (expect (markerp (plist-get (nth 0 criteria) :pom)) :to-be t)
       (expect (markerp (plist-get (nth 1 criteria) :pom)) :to-be t)
       (goto-char (plist-get (nth 1 criteria) :pom))
       (expect (org-get-heading t t t t) :to-equal "Clarity")))))

(describe "org-canvas--rubric-pin-ids (issue #256)"
  (it "pins criterion and rating ids from the live rubric by position and description"
    (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org)))
      (org-canvas--rubric-pin-ids payload (plist-get data :criteria) test-rubric--live)
      (let ((thesis (test-rubric--criterion-hash payload 0))
            (clarity (test-rubric--criterion-hash payload 1)))
        (expect (gethash "id" thesis) :to-equal "_100")
        (expect (gethash "id" clarity) :to-equal "_200")
        (expect (test-rubric--rating-id thesis 0) :to-equal "_101")
        (expect (test-rubric--rating-id thesis 1) :to-equal "_102")
        (expect (test-rubric--rating-id thesis 2) :to-equal "_103")
        (expect (test-rubric--rating-id clarity 0) :to-equal "_201")
        (expect (test-rubric--rating-id clarity 1) :to-equal "_202"))))

  (it "follows a criterion that moved to another position by its description"
    (pcase-let ((`(,data . ,payload)
                 (test-rubric--payload-for
                  "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Clarity :2pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 2 | |
** Thesis :3pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
")))
      (org-canvas--rubric-pin-ids payload (plist-get data :criteria) test-rubric--live)
      (expect (gethash "id" (test-rubric--criterion-hash payload 0)) :to-equal "_200")
      (expect (gethash "id" (test-rubric--criterion-hash payload 1)) :to-equal "_100")))

  (it "lets a stored CANVAS_CRITERION_ID win over the description, so a reworded criterion keeps its id"
    (pcase-let ((`(,data . ,payload)
                 (test-rubric--payload-for
                  "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Thesis statement :3pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _100
:END:
| Rating | Points | Description |
|--------+--------+-------------|
| Complete | 3 | |
| No Marks | 0 | |
** Clarity :2pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 2 | |
")))
      (org-canvas--rubric-pin-ids payload (plist-get data :criteria) test-rubric--live)
      (let ((thesis (test-rubric--criterion-hash payload 0)))
        (expect (gethash "id" thesis) :to-equal "_100")
        ;; A renamed rating is new to Canvas; the other keeps its id.
        (expect (test-rubric--rating-id thesis 0) :to-be nil)
        (expect (test-rubric--rating-id thesis 1) :to-equal "_103"))))

  (it "sends no id for a criterion Canvas does not have, and the stored id for one it dropped"
    (pcase-let ((`(,data . ,payload)
                 (test-rubric--payload-for
                  "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Thesis :3pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
** Depth :4pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 4 | |
** Sources :1pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _300
:END:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 1 | |
")))
      (let ((infos nil))
        (cl-letf (((symbol-function 'org-canvas--log-info)
                   (lambda (_logger fmt &rest args) (push (apply #'format fmt args) infos))))
          (org-canvas--rubric-pin-ids payload (plist-get data :criteria) test-rubric--live))
        (expect (gethash "id" (test-rubric--criterion-hash payload 0)) :to-equal "_100")
        (expect (gethash "id" (test-rubric--criterion-hash payload 1)) :to-be nil)
        (expect (gethash "id" (test-rubric--criterion-hash payload 2)) :to-equal "_300")
        (expect (car infos) :to-match "_300.*does not list"))))

  (it "sends the stored ids alone when the live rubric could not be read"
    (pcase-let ((`(,data . ,payload)
                 (test-rubric--payload-for
                  "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Thesis :3pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _100
:END:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
** Clarity :2pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 2 | |
")))
      (org-canvas--rubric-pin-ids payload (plist-get data :criteria) nil)
      (let ((thesis (test-rubric--criterion-hash payload 0)))
        (expect (gethash "id" thesis) :to-equal "_100")
        (expect (test-rubric--rating-id thesis 0) :to-be nil)
        (expect (gethash "id" (test-rubric--criterion-hash payload 1)) :to-be nil))))

  (it "pins the default Full Marks/No Marks ratings of a criterion without a table"
    (pcase-let ((`(,data . ,payload)
                 (test-rubric--payload-for
                  "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Clarity :2pt:
")))
      (org-canvas--rubric-pin-ids payload (plist-get data :criteria) test-rubric--live)
      (let ((clarity (test-rubric--criterion-hash payload 0)))
        (expect (gethash "id" clarity) :to-equal "_200")
        (expect (test-rubric--rating-id clarity 0) :to-equal "_201")
        (expect (test-rubric--rating-id clarity 1) :to-equal "_202"))))

  (it "gives two criteria of one description two different live ids"
    (pcase-let ((`(,data . ,payload)
                 (test-rubric--payload-for
                  "* Twins
:PROPERTIES:
:CANVAS_ID: 7
:END:
** Item :1pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 1 | |
** Item :1pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 1 | |
")))
      (org-canvas--rubric-pin-ids
       payload (plist-get data :criteria)
       '((id . 7) (data . [((id . "a") (description . "Item") (points . 1) (ratings . []))
                          ((id . "b") (description . "Item") (points . 1) (ratings . []))])))
      (expect (gethash "id" (test-rubric--criterion-hash payload 0)) :to-equal "a")
      (expect (gethash "id" (test-rubric--criterion-hash payload 1)) :to-equal "b")))

  (it "leaves a payload without criteria alone"
    (expect (org-canvas--rubric-pin-ids (make-hash-table :test 'equal) nil test-rubric--live)
            :not :to-throw)))

(defmacro test-rubric--with-recording-api (responder &rest body)
  "Run BODY with `org-canvas-api-request' answering through RESPONDER.
RESPONDER is called with METHOD and URL and returns the reply, or
signals.  Every call is recorded in `calls' as (METHOD URL DATA), oldest
first, for BODY to inspect."
  (declare (indent 1))
  `(let ((calls nil))
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (method url &rest args)
                  (setq calls (append calls (list (list method url (plist-get args :data)))))
                  (funcall ,responder method url))))
       ,@body)))

(defun test-rubric--live-responder (&optional put-reply)
  "Return a responder serving `test-rubric--live' on GET and PUT-REPLY on PUT."
  (lambda (method url)
    (cond
     ((and (eq method 'GET) (string-match-p "rubrics/138462" url)) test-rubric--live)
     ((eq method 'PUT) (or put-reply `((rubric . ,test-rubric--live))))
     (t '((id . 1))))))

(describe "org-canvas--rubric-push-to-api on a rubric several assignments grade with (issue #255)"
  (it "reads the rubric with its associations and sends the pinned ids"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api (test-rubric--live-responder)
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas-detect-conflicts nil))
          (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
          (let ((put (cl-find 'PUT calls :key #'car)))
            (expect put :to-be-truthy)
            (expect (gethash "id" (test-rubric--criterion-hash (nth 2 put) 0))
                    :to-equal "_100"))))))

  (it "takes all but one assignment off, PUTs, and puts them back with their flags"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api (test-rubric--live-responder)
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas-detect-conflicts nil))
          (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
          (expect (mapcar (lambda (c) (list (nth 0 c) (file-name-nondirectory (nth 1 c))))
                          (cl-remove 'GET calls :key #'car))
                  :to-equal '((DELETE "902") (DELETE "903") (PUT "138462")
                              (POST "rubric_associations") (POST "rubric_associations")))
          (let* ((posts (cl-remove-if-not (lambda (c) (eq (car c) 'POST)) calls))
                 (first (gethash "rubric_association" (nth 2 (nth 0 posts))))
                 (second (gethash "rubric_association" (nth 2 (nth 1 posts)))))
            (expect (gethash "rubric_id" first) :to-equal 138462)
            (expect (gethash "association_id" first) :to-equal 5002)
            (expect (gethash "association_type" first) :to-equal "Assignment")
            (expect (gethash "purpose" first) :to-equal "grading")
            (expect (gethash "use_for_grading" first) :to-be t)
            (expect (gethash "hide_points" first) :to-be t)
            (expect (gethash "hide_score_total" first) :to-be nil)
            (expect (gethash "association_id" second) :to-equal 5003)
            (expect (gethash "use_for_grading" second) :to-equal :json-false))))))

  (it "puts the assignments back even when the PUT fails"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api
          (lambda (method url)
            (cond
             ((and (eq method 'GET) (string-match-p "rubrics/138462" url)) test-rubric--live)
             ((eq method 'PUT) (signal 'error '("HTTP 500 Internal Server Error")))
             (t '((id . 1)))))
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas-detect-conflicts nil))
          (expect (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
                  :to-throw 'error)
          (expect (cl-count 'POST calls :key #'car) :to-equal 2)))))

  (it "puts back only the associations it managed to take off"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api
          (lambda (method url)
            (cond
             ((and (eq method 'GET) (string-match-p "rubrics/138462" url)) test-rubric--live)
             ((and (eq method 'DELETE) (string-match-p "rubric_associations/903" url))
              (signal 'error '("HTTP 404 Not Found")))
             ((eq method 'PUT) `((rubric . ,test-rubric--live)))
             (t '((id . 1)))))
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas-detect-conflicts nil))
          ;; The PUT would make a second rubric, so it is not sent.
          (expect (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
                  :to-throw 'org-canvas-api-error)
          (expect (cl-find 'PUT calls :key #'car) :to-be nil)
          (let ((posts (cl-remove-if-not (lambda (c) (eq (car c) 'POST)) calls)))
            (expect (length posts) :to-equal 1)
            (expect (gethash "association_id" (gethash "rubric_association" (nth 2 (car posts))))
                    :to-equal 5002))))))

  (it "names the assignment when an association cannot be put back"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api
          (lambda (method url)
            (cond
             ((and (eq method 'GET) (string-match-p "rubrics/138462" url)) test-rubric--live)
             ((eq method 'POST) (signal 'error '("HTTP 400 Bad Request")))
             ((eq method 'PUT) `((rubric . ,test-rubric--live)))
             (t '((id . 1)))))
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas-detect-conflicts nil)
                    (errors nil))
          (cl-letf (((symbol-function 'org-canvas--log-error)
                     (lambda (_logger fmt &rest args) (push (apply #'format fmt args) errors))))
            (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload))
          (expect (length errors) :to-equal 2)
          (expect (car errors) :to-match "assignment 5003.*the next push of this rubric puts it back")
          (expect (cadr errors) :to-match "'Closer 2'")))))

  (it "leaves a rubric one assignment grades with alone (issue #123)"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api
          (lambda (method url)
            (cond
             ((and (eq method 'GET) (string-match-p "rubrics/138462" url))
              `((id . 138462) (points_possible . 5) (data . [])
                (associations . [((id . 901) (association_type . "Assignment")
                                  (association_id . 5001))])))
             ((eq method 'PUT) '((rubric . ((id . 138462) (points_possible . 5)))))
             (t '((id . 1)))))
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas-detect-conflicts nil))
          (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
          (expect (mapcar #'car calls) :to-equal '(GET PUT))))))

  (it "does nothing but the PUT preview under a dry run"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api (test-rubric--live-responder)
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                    (org-canvas--dry-run t))
          (expect (org-canvas--dry-run-response-p
                   (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload))
                  :to-be-truthy)
          (expect calls :to-be nil)))))

  (it "sends nothing when the rubric cannot be read first"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api
          (lambda (method _url)
            (when (eq method 'GET) (signal 'error '("HTTP 502 Bad Gateway"))))
        (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org)))
          (expect (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
                  :to-throw 'org-canvas-api-error)
          (expect (mapcar #'car calls) :to-equal '(GET))))))

  (it "still PUTs, with the stored ids, when Canvas no longer has the rubric"
    (with-org-canvas-test-config
      (test-rubric--with-recording-api
          (lambda (method _url)
            (cond
             ((eq method 'GET) (signal 'error '("HTTP 404 Not Found")))
             (t `((rubric . ,test-rubric--live)))))
        (pcase-let ((`(,data . ,payload)
                     (test-rubric--payload-for
                      "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
** Thesis :3pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _100
:END:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
"))
                    (org-canvas-detect-conflicts nil)
                    (warnings nil))
          (cl-letf (((symbol-function 'org-canvas--log-warning)
                     (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings))))
            (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload))
          (expect (mapcar #'car calls) :to-equal '(GET PUT))
          (expect (gethash "id" (test-rubric--criterion-hash (nth 2 (nth 1 calls)) 0))
                  :to-equal "_100")
          (expect (car (last warnings)) :to-match "Canvas has no rubric 138462")))))

  (it "creates without reading anything first"
    (with-test-api
      (pcase-let ((`(,data . ,payload)
                   (test-rubric--payload-for
                    "* New Rubric
** Thesis :3pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
")))
        (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
        (expect (mapcar #'car test-org-canvas-api-calls) :to-equal '(POST))))))

;;;; Assignment Baselines After a Rubric Update (issue #470)

(defconst test-rubric470-assignments
  (concat "* Closer 1\n:PROPERTIES:\n:CANVAS_ID: 5001\n"
          ":CANVAS_UPDATED_AT: 2026-10-01T10:00:00Z\n:PAYLOAD_HASH: abc123\n:END:\n"
          "* Closer 2\n:PROPERTIES:\n:CANVAS_ID: 5002\n"
          ":CANVAS_UPDATED_AT: 2026-10-01T10:00:00Z\n:END:\n")
  "assignments.org for `test-rubric--live': 5001 and 5002 stamped, 5003 absent.")

(defun test-rubric470-responder (before &optional put-error extra)
  "Return a responder for a rubric update and its assignments' reads.
BEFORE maps an assignment id to its `updated_at' until the PUT, which
moves every assignment to 2026-10-01T12:00:00Z; PUT-ERROR, when
non-nil, makes the PUT signal it after the move.  EXTRA is an alist
added to every assignment read."
  (let ((written nil))
    (lambda (method url)
      (cond
       ((and (eq method 'GET) (string-match-p "rubrics/138462" url))
        test-rubric--live)
       ((and (eq method 'GET) (string-match-p "assignments/[0-9]+/overrides" url))
        [])
       ((and (eq method 'GET) (string-match "assignments/\\([0-9]+\\)\\'" url))
        (let ((id (string-to-number (match-string 1 url))))
          (append `((id . ,id)
                    (updated_at . ,(if written "2026-10-01T12:00:00Z"
                                     (alist-get id before))))
                  extra)))
       ((eq method 'PUT)
        (setq written t)
        (when put-error (signal 'error (list put-error)))
        `((rubric . ,test-rubric--live)))
       (t (setq written t) '((id . 1)))))))

(defun test-rubric470-run (responder &optional body)
  "Push the Closer rubric through RESPONDER against an assignments.org.
BODY, a function, runs with the calls list before the file is read
back.  Return (FILE-TEXT . CALLS)."
  (let ((dir (make-temp-file "rubric470-" t)))
    (unwind-protect
        (let ((file (expand-file-name "assignments.org" dir)))
          (with-temp-file file (insert test-rubric470-assignments))
          (let ((org-canvas-assignments-file file))
            (with-org-canvas-test-config
              (test-rubric--with-recording-api responder
                (pcase-let ((`(,data . ,payload)
                             (test-rubric--payload-for test-rubric--closer-org))
                            (org-canvas-detect-conflicts nil))
                  (condition-case nil
                      (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
                    (error nil))
                  (when body (funcall body calls))
                  (let ((buf (find-buffer-visiting file)))
                    (when buf
                      (with-current-buffer buf (set-buffer-modified-p nil))
                      (kill-buffer buf)))
                  (cons (with-temp-buffer
                          (insert-file-contents file)
                          (buffer-string))
                        calls))))))
      (delete-directory dir t))))

(defun test-rubric470-stamp (text id)
  "Return the CANVAS_UPDATED_AT of the heading of ID in TEXT."
  (with-temp-buffer
    (insert text)
    (org-mode)
    (let ((pos (org-find-property "CANVAS_ID" id)))
      (and pos (org-entry-get pos "CANVAS_UPDATED_AT")))))

(describe "org-canvas--rubric-push-to-api restamps its assignments (issue #470)"
  (it "restamps a heading that agreed with Canvas and keeps one that had drifted"
    (let* ((result (test-rubric470-run
                    (test-rubric470-responder
                     '((5001 . "2026-10-01T10:00:00Z")
                       (5002 . "2026-10-01T11:00:00Z")))))
           (text (car result)))
      (expect (test-rubric470-stamp text "5001") :to-equal "2026-10-01T12:00:00Z")
      (expect text :to-match ":PAYLOAD_HASH: abc123")
      (expect (test-rubric470-stamp text "5002") :to-equal "2026-10-01T10:00:00Z")
      ;; 5001 is read before and after; 5002 before only; 5003 has no heading.
      (expect (cl-count-if (lambda (c) (string-match-p "assignments/5001\\'" (nth 1 c)))
                           (cdr result))
              :to-equal 2)
      (expect (cl-count-if (lambda (c) (string-match-p "assignments/5002\\'" (nth 1 c)))
                           (cdr result))
              :to-equal 1)
      (expect (cl-find-if (lambda (c) (string-match-p "assignments/5003" (nth 1 c)))
                          (cdr result))
              :to-be nil)))

  (it "reads the assignments before the PUT and restamps after it"
    (let* ((result (test-rubric470-run
                    (test-rubric470-responder
                     '((5001 . "2026-10-01T10:00:00Z")
                       (5002 . "2026-10-01T10:00:00Z")))))
           (calls (cdr result))
           (put (cl-position 'PUT calls :key #'car))
           (reads (cl-loop for c in calls for i from 0
                           when (string-match-p "assignments/500[12]\\'" (nth 1 c))
                           collect i)))
      (expect (test-rubric470-stamp (car result) "5002") :to-equal "2026-10-01T12:00:00Z")
      (expect (cl-count-if (lambda (i) (< i put)) reads) :to-equal 2)
      (expect (cl-count-if (lambda (i) (> i put)) reads) :to-equal 2)))

  (it "restamps even when the PUT fails, since the associations were written again"
    (let ((result (test-rubric470-run
                   (test-rubric470-responder
                    '((5001 . "2026-10-01T10:00:00Z")
                      (5002 . "2026-10-01T10:00:00Z"))
                    "HTTP 500 Internal Server Error"))))
      (expect (test-rubric470-stamp (car result) "5001") :to-equal "2026-10-01T12:00:00Z")))

  (it "takes a newer timestamp a scheduled date explains for agreement (issue #453)"
    (let ((result (test-rubric470-run
                   (test-rubric470-responder
                    '((5001 . "2026-10-01T11:00:05Z")
                      (5002 . "2026-10-01T11:30:00Z"))
                    nil '((unlock_at . "2026-10-01T11:00:00Z"))))))
      (expect (test-rubric470-stamp (car result) "5001") :to-equal "2026-10-01T12:00:00Z")
      (expect (test-rubric470-stamp (car result) "5002") :to-equal "2026-10-01T10:00:00Z")))

  (it "logs the drifted heading it leaves alone"
    (let ((infos nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_logger fmt &rest args) (push (apply #'format fmt args) infos))))
        (test-rubric470-run
         (test-rubric470-responder
          '((5001 . "2026-10-01T10:00:00Z")
            (5002 . "2026-10-01T11:00:00Z")))))
      (expect (cl-some (lambda (m) (string-match-p "'Closer 2' did not agree" m)) infos)
              :to-be-truthy)
      (expect (cl-some (lambda (m) (string-match-p "'Closer 1' restamped to" m)) infos)
              :to-be-truthy)))

  (it "warns and keeps the stamp when the restamp cannot be written"
    (let ((warnings nil) (result nil))
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings)))
                ((symbol-function 'org-canvas-org-set-property)
                 (lambda (&rest _) (error "Buffer is read-only"))))
        (setq result (test-rubric470-run
                      (test-rubric470-responder
                       '((5001 . "2026-10-01T10:00:00Z")
                         (5002 . "2026-10-01T11:00:00Z"))))))
      (expect (test-rubric470-stamp (car result) "5001") :to-equal "2026-10-01T10:00:00Z")
      (expect (car warnings) :to-match "Could not restamp 'Closer 1'")))

  (it "reads no assignment when assignments.org does not exist"
    (let ((org-canvas-assignments-file "/nonexistent/rubric470/assignments.org"))
      (with-org-canvas-test-config
        (test-rubric--with-recording-api (test-rubric--live-responder)
          (pcase-let ((`(,data . ,payload) (test-rubric--payload-for test-rubric--closer-org))
                      (org-canvas-detect-conflicts nil))
            (org-canvas--rubric-push-to-api (plist-put data :pom nil) payload)
            (expect (cl-find-if (lambda (c) (string-match-p "assignments/" (nth 1 c)))
                                calls)
                    :to-be nil))))))

  (it "leaves a heading with no stamp of its own unread"
    (with-test-api
      (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_ID: 5001\n:END:\n"
        (expect (org-canvas--assignment-stamp-current-p (point) 5001 "A")
                :to-be nil)
        (expect test-org-canvas-api-calls :to-equal nil)))))

(describe "org-canvas--rubric-warn-points-moved (issue #255)"
  (it "warns when the total changed and an assignment grades with the rubric"
    (let ((warnings nil))
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings))))
        (org-canvas--rubric-warn-points-moved
         '(:title "Closer Rubric") test-rubric--live
         '((rubric . ((id . 138462) (points_possible . 6))))))
      (expect (car warnings) :to-match "worth 6 points, not 5")
      (expect (car warnings) :to-match "2 assignment")))

  (it "says nothing when the total is unchanged, the push stopped short, or nothing grades with it"
    (let ((warnings nil))
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings))))
        (org-canvas--rubric-warn-points-moved
         '(:title "R") test-rubric--live '((rubric . ((points_possible . 5)))))
        (org-canvas--rubric-warn-points-moved '(:title "R") test-rubric--live 'conflict)
        (org-canvas--rubric-warn-points-moved
         '(:title "R") '((points_possible . 5) (associations . []))
         '((rubric . ((points_possible . 9))))))
      (expect warnings :to-be nil))))

(describe "org-canvas--rubric-finalize stamps criterion ids (issue #256)"
  (it "writes CANVAS_CRITERION_ID on each criterion heading, in response order"
    (with-temp-org-buffer test-rubric--closer-org
      (org-back-to-heading)
      (let ((data (org-canvas--rubric-parse-entry)))
        (org-canvas--rubric-finalize data `((rubric . ,test-rubric--live)))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* Thesis")
        (expect (org-entry-get (point) "CANVAS_CRITERION_ID") :to-equal "_100")
        (re-search-forward "^\\*\\* Clarity")
        (expect (org-entry-get (point) "CANVAS_CRITERION_ID") :to-equal "_200")
        (goto-char (point-min))
        (expect (org-entry-get (point) "CANVAS_ID") :to-equal "138462"))))

  (it "stamps nothing when Canvas lists a different number of criteria"
    (with-temp-org-buffer test-rubric--closer-org
      (org-back-to-heading)
      (let ((data (org-canvas--rubric-parse-entry)))
        (org-canvas--rubric-finalize
         data '((rubric . ((id . 138462) (data . [((id . "_100") (description . "Thesis"))])))))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* Thesis")
        (expect (org-entry-get (point) "CANVAS_CRITERION_ID") :to-be nil)))))

(describe "org-canvas--rubric-pull-item writes criterion ids (issue #256)"
  (it "puts CANVAS_CRITERION_ID in each criterion's drawer, beside OUTCOME when there is one"
    (with-temp-org-buffer
     "* Closer Rubric
:PROPERTIES:
:CANVAS_ID: 138462
:END:
"
     (org-back-to-heading)
     (org-canvas--rubric-pull-item
      '((id . 138462) (title . "Closer Rubric")
        (data . [((id . "_100") (description . "Thesis") (points . 3)
                  (learning_outcome_id . 51479)
                  (ratings . [((id . "_101") (description . "Full Marks") (points . 3))]))
                 ((id . "_200") (description . "Clarity") (points . 2)
                  (ratings . [((id . "_201") (description . "Full Marks") (points . 2))]))]))
      (point))
     (expect (buffer-string)
             :to-match "\\*\\* Thesis :3pt:\n:PROPERTIES:\n:CANVAS_CRITERION_ID: _100\n:OUTCOME: 51479\n:END:\n")
     (expect (buffer-string)
             :to-match "\\*\\* Clarity :2pt:\n:PROPERTIES:\n:CANVAS_CRITERION_ID: _200\n:END:\n")
     ;; What a pull wrote, the next push reads back.
     (goto-char (point-min))
     (let ((criteria (plist-get (org-canvas--rubric-parse-entry) :criteria)))
       (expect (mapcar (lambda (c) (plist-get c :canvas-criterion-id)) criteria)
               :to-equal '("_100" "_200"))))))

(describe "rubric search (mocked)"
  (it "searches rubrics endpoint"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("rubrics" . [((id . 100) (title . "Essay Rubric"))])))
      (org-canvas--search-item "rubrics" "Essay Rubric" :params nil)
      (expect-api-called 'GET "rubrics")))

  (it "returns matching rubric"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("rubrics" . [((id . 100) (title . "Rubric A"))
                            ((id . 101) (title . "Rubric B"))])))
      (let ((result (org-canvas--search-item "rubrics" "Rubric A" :params nil)))
        (expect (alist-get 'id result) :to-equal 100)))))

;;;; Rubric Dissociation

(defun test-rubrics-754--dissociate (rubrics &optional failing)
  "Dissociate RUBRICS, a list of (ID . ASSOCIATIONS), on a mocked Canvas.
A request whose URL matches FAILING signals.  Return (COUNT DELETED
WARNINGS), DELETED the association ids sent, in order."
  (let ((deleted nil) (warnings nil))
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (when (and failing (string-match-p failing url))
                     (error "500 Internal Server Error"))
                   (let ((id (string-to-number (car (last (split-string url "/"))))))
                     (if (eq method 'GET)
                         `((id . ,id) (associations . ,(vconcat (cdr (assq id rubrics)))))
                       (expect url :to-match "/rubric_associations/")
                       (push id deleted)
                       nil))))
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings))))
        (list (org-canvas--rubric-dissociate-all
               (mapcar (lambda (r) `((id . ,(car r)) (title . ,(format "R%s" (car r)))))
                       rubrics))
              (nreverse deleted) warnings)))))

(defun test-rubrics-754--assoc (id type)
  "Return the association ID of TYPE as Canvas lists it."
  `((id . ,id) (association_type . ,type) (association_id . ,(+ 1000 id))))

(describe "org-canvas--rubric-dissociate-all (issue #754)"
  (it "deletes each assignment's association by its own id, never the rubric's"
    (let ((run (test-rubrics-754--dissociate
                (list (list 7 (test-rubrics-754--assoc 501 "Course")
                            (test-rubrics-754--assoc 502 "Assignment")
                            (test-rubrics-754--assoc 503 "Assignment"))
                      (list 8 (test-rubrics-754--assoc 504 "Assignment"))
                      (list 9)))))
      (expect (nth 0 run) :to-equal 3)
      (expect (nth 1 run) :to-equal '(502 503 504))))

  (it "warns about a delete that fails and goes on"
    (let ((run (test-rubrics-754--dissociate
                (list (list 7 (test-rubrics-754--assoc 502 "Assignment")
                            (test-rubrics-754--assoc 503 "Assignment")))
                "rubric_associations/502")))
      (expect (nth 0 run) :to-equal 1)
      (expect (nth 1 run) :to-equal '(503))
      (expect (car (nth 2 run)) :to-match "Dissociation failed: 500")))

  (it "warns about a rubric it cannot read and goes on"
    (let ((run (test-rubrics-754--dissociate
                (list (list 7 (test-rubrics-754--assoc 502 "Assignment"))
                      (list 8 (test-rubrics-754--assoc 504 "Assignment")))
                "rubrics/7\\'")))
      (expect (nth 1 run) :to-equal '(504))
      (expect (car (nth 2 run)) :to-match "assignments of rubric 7 'R7'")))

  (it "does nothing in a course with no rubrics"
    (expect (test-rubrics-754--dissociate nil) :to-equal '(0 nil nil))))

(describe "org-canvas--rubric-log-diagnostics (mocked)"
  (it "fetches rubric detail and assignments on failure"
    (with-org-canvas-test-config
      (let ((get-urls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (eq method 'GET)
                       (push url get-urls))
                     (cond
                      ((string-match "rubrics/555" url)
                       '((id . 555) (title . "Stuck Rubric")
                         (context_type . "Course") (context_id . 99999)
                         (reusable . t) (read_only . :json-false)
                         (assessments . [((id . 1) (assessment_type . "grading")
                                          (artifact_type . "Submission")
                                          (artifact_id . 42) (score . 85))])))
                      ((string-match "assignments" url)
                       [((id . 10) (name . "HW1") (rubric_id . 555)
                         (rubric_settings . ((id . 801))))])
                      (t nil)))))
          (org-canvas--rubric-log-diagnostics
           555 '((id . 555) (title . "Stuck Rubric") (points_possible . 100)))
          (expect (cl-some (lambda (u) (string-match "rubrics/555" u)) get-urls)
                  :to-be-truthy)
          (expect (cl-some (lambda (u) (string-match "assignments" u)) get-urls)
                  :to-be-truthy)))))

  (it "handles errors in diagnostic fetch gracefully"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Network error")))))
        (org-canvas--rubric-log-diagnostics 999 '((id . 999) (title . "Bad")))))))

(describe "org-canvas-delete-all-rubrics (mocked)"
  (it "dissociates rubrics before deleting"
    (let ((temp-dir (make-temp-file "rubrics-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "rubrics.org" temp-dir))
                 (dissociate-called nil)
                 (deleted-count 0))
            (with-temp-file org-file
              (insert "* Rubric
:PROPERTIES:
:CANVAS_ID: 111
:END:
** Item :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"))
            (let ((org-canvas-rubrics-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'org-canvas--rubric-dissociate-all)
                           (lambda (_) (setq dissociate-called t) 0))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (method _url &rest _args)
                             (cond
                              ((eq method 'GET)
                               [((id . 111) (title . "Rubric"))])
                              ((eq method 'DELETE)
                               (setq deleted-count (1+ deleted-count))
                               nil)))))
                  (org-canvas-delete-all-rubrics)
                  (expect dissociate-called :to-be t)
                  (expect deleted-count :to-equal 1)))))
        (delete-directory temp-dir t))))

  (it "snapshots what it is about to delete before the deletes (issue #555)"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas--rubric-dissociate-all)
                     (lambda (_) 0))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest _args)
                       (when (eq method 'GET)
                         ;; A rubric no Org heading claims: nothing else
                         ;; records that it ever existed.
                         [((id . 111) (title . "Web-made Rubric"))]))))
            (let ((org-canvas-rubrics-file "/nonexistent"))
              (org-canvas-delete-all-rubrics)))
          (let ((files (directory-files snapshot-dir t "-rubrics-all\\.json\\'")))
            (expect (length files) :to-equal 1)
            (expect (test-org-canvas-delete--snapshot-titles (car files))
                    :to-equal '("Web-made Rubric")))))))

  (it "counts and snapshots a rubric Canvas deletes with its last association (issue #754)"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (with-sync-test-env
          (let ((gone nil) (said nil))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                      ((symbol-function 'org-canvas-api-request)
                       (lambda (method url &rest _args)
                         (cond
                          ((string-match-p "rubrics\\'" url)
                           (if gone [] [((id . 111) (title . "Only on A"))]))
                          ((string-match-p "rubric_associations/502\\'" url)
                           (setq gone t) nil)
                          (gone (error "Rubric not found (HTTP 404)"))
                          ((eq method 'GET)
                           '((id . 111)
                             (associations . [((id . 502) (association_type . "Assignment")
                                               (association_id . 9))])))))))
              (let ((org-canvas-rubrics-file "/nonexistent"))
                (org-canvas-delete-all-rubrics)))
            (expect gone :to-be t)
            (expect (cl-some (lambda (m) (string-match-p "complete\\. 1 removed" m)) said)
                    :to-be-truthy)
            (expect (test-org-canvas-delete--snapshot-titles
                     (car (directory-files snapshot-dir t "-rubrics-all\\.json\\'")))
                    :to-equal '("Only on A")))))))

  (it "calls diagnostics when rubric still exists after failed deletion"
    (with-org-canvas-test-config
      (let ((diagnostics-called nil))
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas--rubric-dissociate-all)
                     (lambda (_) 0))
                    ((symbol-function 'org-canvas--rubric-log-diagnostics)
                     (lambda (id _data)
                       (push id diagnostics-called)))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ((and (eq method 'GET) (string-match-p "rubrics$" url))
                         [((id . 200) (title . "OK Rubric"))
                          ((id . 201) (title . "Bad Rubric"))])
                        ((and (eq method 'GET) (string-match "rubrics/201" url))
                         '((id . 201) (title . "Bad Rubric")))
                        ((and (eq method 'DELETE) (string-match "200" url))
                         nil)
                        ((and (eq method 'DELETE) (string-match "201" url))
                         (signal 'error '("500 Internal Server Error")))))))
            (let ((org-canvas-rubrics-file "/nonexistent"))
              (org-canvas-delete-all-rubrics)
              (expect (length diagnostics-called) :to-equal 1)
              (expect (car diagnostics-called) :to-equal 201)))))))

  (it "counts rubric as deleted when DELETE returns 500 but GET returns 404"
    (with-org-canvas-test-config
      (let ((diagnostics-called nil))
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas--rubric-dissociate-all)
                     (lambda (_) 0))
                    ((symbol-function 'org-canvas--rubric-log-diagnostics)
                     (lambda (id _data)
                       (push id diagnostics-called)))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ((and (eq method 'GET) (string-match-p "rubrics$" url))
                         [((id . 300) (title . "Ghost Rubric"))])
                        ((and (eq method 'GET) (string-match "rubrics/300" url))
                         (signal 'error '("HTTP error 404")))
                        ((and (eq method 'DELETE) (string-match "300" url))
                         (signal 'error '("500 Internal Server Error")))))))
            (let ((org-canvas-rubrics-file "/nonexistent"))
              (org-canvas-delete-all-rubrics)
              (expect diagnostics-called :to-be nil))))))))

;;;; Stage 4: Finalize

(describe "org-canvas--rubric-finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Test Rubric
:PROPERTIES:
:END:
** Item :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 10 | |
"
     (org-back-to-heading)
     (let ((data (list :title "Test Rubric" :pom (point-marker)))
           (response '((rubric . ((id . 99999))))))
       (org-canvas--rubric-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "99999"))))

  (it "handles response with id at top level"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
** Item :5pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 5 | |
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((id . 88888))))
       (org-canvas--rubric-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "88888"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
** Item :5pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 5 | |
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((id . 77777))))
       (org-canvas--rubric-finalize data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))))

  (it "signals, and saves nothing, when the response has no id"
    (with-temp-org-buffer
     "* No ID Rubric
:PROPERTIES:
:END:
** Item :5pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 5 | |
"
     (org-back-to-heading)
     (let ((data (list :title "No ID Rubric" :pom (point-marker)))
           (response '((error . "something went wrong"))))
       (expect (org-canvas--rubric-finalize data response)
               :to-throw 'org-canvas-api-error)
       (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))

  (it "warns when Canvas answers an update with a different rubric (issue #123)"
    (with-temp-org-buffer
     "* Moved Rubric
:PROPERTIES:
:CANVAS_ID: 133477
:END:
** Item :5pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 5 | |
"
     (org-back-to-heading)
     (let ((warnings nil))
       (cl-letf (((symbol-function 'org-canvas--log-warning)
                  (lambda (_logger fmt &rest args)
                    (push (apply #'format fmt args) warnings))))
         (org-canvas--rubric-finalize
          (list :title "Moved Rubric" :canvas-id "133477" :pom (point-marker))
          '((rubric . ((id . 138234))))))
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "138234")
       (expect (car warnings) :to-match "re-push the assignments")
       (expect (car warnings) :to-match "restore CANVAS_ID 133477 and delete 138234"))))

  (it "says nothing when the update kept the id"
    (with-temp-org-buffer
     "* Kept Rubric
:PROPERTIES:
:CANVAS_ID: 133477
:END:
** Item :5pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 5 | |
"
     (org-back-to-heading)
     (let ((warnings nil))
       (cl-letf (((symbol-function 'org-canvas--log-warning)
                  (lambda (_logger fmt &rest args)
                    (push (apply #'format fmt args) warnings))))
         (org-canvas--rubric-finalize
          (list :title "Kept Rubric" :canvas-id "133477" :pom (point-marker))
          '((rubric . ((id . 133477))))))
       (expect warnings :to-be nil)))))

;;;; Pull Function Tests (new format)

(describe "org-canvas--rubric-pull-item"
  (it "emits a child heading per criterion with sub-table"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (let ((item '((id . 1) (title . "My Rubric")
                   (data . [((description . "Quality")
                             (points . 10)
                             (long_description . "Well written")
                             (ratings . [((description . "Full Marks") (points . 10))
                                         ((description . "No Marks") (points . 0))]))]))))
       (org-canvas--rubric-pull-item item (point))
       (let ((output (buffer-string)))
         (expect output :to-match "^\\*\\* Quality[ \t]+:10pt:$")
         (expect output :to-match "Well written")
         (expect output :to-match "| Rating | Points | Description |")
         (expect output :to-match "Full Marks")
         (expect output :to-match "No Marks")))))

  (it "always emits sub-table even for default Full/No Marks ratings"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (let ((item '((id . 1) (title . "My Rubric")
                   (data . [((description . "Quality")
                             (points . 10)
                             (long_description . "")
                             (ratings . [((description . "Full Marks") (points . 10))
                                         ((description . "No Marks") (points . 0))]))]))))
       (org-canvas--rubric-pull-item item (point))
       (let ((output (buffer-string)))
         (expect output :to-match "| Rating | Points | Description |")
         (expect output :to-match "Full Marks")
         (expect output :to-match "No Marks")))))

  (it "emits OUTCOME property when criterion has learning_outcome_id"
    (cl-letf (((symbol-function 'org-canvas--rubric-outcome-title)
               (lambda (_id) "Communication")))
      (with-temp-org-buffer
       "* Outcomey Rubric
:PROPERTIES:
:CANVAS_ID: 200
:END:
"
       (org-back-to-heading)
       (let ((item '((id . 200) (title . "Outcomey Rubric")
                     (data . [((description . "Articulates clearly")
                               (points . 4)
                               (long_description . "")
                               (learning_outcome_id . 999)
                               (ratings . [((description . "Full Marks") (points . 4))
                                           ((description . "No Marks") (points . 0))]))]))))
         (org-canvas--rubric-pull-item item (point))
         (let ((output (buffer-string)))
           (expect output :to-match
                   ":OUTCOME:[ ]+\\[\\[file:outcomes\\.org::\\*Communication"))))))

  (it "escapes pipe characters in criterion descriptions"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (let ((item '((id . 1) (title . "My Rubric")
                   (data . [((description . "Good|Bad")
                             (points . 5)
                             (long_description . "")
                             (ratings . [((description . "Full Marks") (points . 5))]))]))))
       (org-canvas--rubric-pull-item item (point))
       (expect (buffer-string) :to-match "Good/Bad"))))

  (it "does nothing for nil criteria"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
Keep this body
"
     (org-back-to-heading)
     (let ((item '((id . 1) (title . "My Rubric"))))
       (org-canvas--rubric-pull-item item (point))
       (expect (buffer-string) :to-match "Keep this body"))))

  (it "sorts rating rows by points descending"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (let ((item '((id . 1) (title . "My Rubric")
                   (data . [((description . "Quality")
                             (points . 10)
                             (long_description . "")
                             (ratings . [((description . "Poor") (points . 0))
                                         ((description . "Excellent") (points . 10))
                                         ((description . "Good") (points . 7))]))]))))
       (org-canvas--rubric-pull-item item (point))
       (let* ((content (buffer-string))
              (exc-pos (string-match "Excellent" content))
              (good-pos (string-match "Good" content))
              (poor-pos (string-match "Poor" content)))
         (expect exc-pos :to-be-truthy)
         (expect (< exc-pos good-pos) :to-be t)
         (expect (< good-pos poor-pos) :to-be t))))))

(describe "org-canvas-pull-rubrics"
  (it "pulls rubrics from Canvas"
    (let* ((temp-dir (make-temp-file "pull-rubric-test" t))
           (rubrics-file (expand-file-name "rubrics.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-rubrics-file rubrics-file))
            (with-org-canvas-test-config
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((id . 1) (title . "Essay Rubric")
                                (data . [((description . "Thesis")
                                          (points . 20)
                                          (long_description . "")
                                          (ratings . [((description . "Full Marks") (points . 20))
                                                      ((description . "No Marks") (points . 0))]))])))))
                          ((symbol-function 'y-or-n-p) (lambda (_) t)))
                  (org-canvas-pull-rubrics)
                  (with-current-buffer (find-file-noselect rubrics-file)
                    (expect (buffer-string) :to-match "Essay Rubric")
                    (expect (buffer-string) :to-match "Thesis"))))))
        (let ((buf (find-buffer-visiting rubrics-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; Rubric Diagnostics Tests

(describe "org-canvas--rubric-log-detail"
  (it "logs assessment info when present"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   '((id . 1)
                     (context_type . "Course")
                     (context_id . 99)
                     (reusable . t)
                     (read_only . nil)
                     (assessments . [((id . 5) (assessment_type . "grading")
                                      (artifact_type . "Submission")
                                      (artifact_id . 10) (score . 85))])))))
        (org-canvas--rubric-log-detail 1)
        (expect 'org-canvas--log-warning :to-have-been-called))))

  (it "logs when no assessments"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   '((id . 1) (context_type . "Course") (context_id . 99)
                     (reusable . nil) (read_only . nil) (assessments . nil)))))
        (org-canvas--rubric-log-detail 1)
        (expect 'org-canvas--log-warning :to-have-been-called))))

  (it "handles API error"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("404 Not Found")))))
        (org-canvas--rubric-log-detail 1)
        (expect 'org-canvas--log-warning :to-have-been-called)))))

(describe "org-canvas--rubric-find-linked-assignments"
  (it "returns empty list when no assignments match"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   [((id . 1) (name . "HW") (rubric_id . 999))])))
        (let ((result (org-canvas--rubric-find-linked-assignments "123")))
          (expect result :to-equal nil))))))

(describe "org-canvas--rubric-log-linked-assignments"
  (it "logs warning when no assignments reference the rubric"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   [((id . 1) (name . "HW1") (rubric_id . 999))
                    ((id . 2) (name . "HW2") (rubric_id . 888))])))
        (org-canvas--rubric-log-linked-assignments "123")
        (expect 'org-canvas--log-warning :to-have-been-called-with
                org-canvas--logger
                "  [Assignments] No assignments reference this rubric"))))

  (it "handles API error gracefully"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Server error")))))
        (org-canvas--rubric-log-linked-assignments "123")
        (expect 'org-canvas--log-warning :to-have-been-called)))))

(describe "deleting a rubric clears its criteria's ids (#331)"
  :var (temp-dir org-file)
  (before-each
    (setq temp-dir (make-temp-file "rubrics-331" t)
          org-file (expand-file-name "rubrics.org" temp-dir))
    (with-temp-file org-file
      (insert "* Rubric
:PROPERTIES:
:CANVAS_ID: 111
:END:
** Thesis :3pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _100
:OUTCOME: 51479
:END:
** Clarity :2pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _200
:END:
")))
  (after-each
    (let ((buf (find-buffer-visiting org-file)))
      (when buf
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))
    (delete-directory temp-dir t))

  (it "clears CANVAS_CRITERION_ID under a rubric delete-all removed"
    (with-org-canvas-test-config
      (let ((org-canvas-rubrics-file org-file))
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas--rubric-dissociate-all)
                     (lambda (_) 0))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest _)
                       (when (eq method 'GET)
                         [((id . 111) (title . "Rubric"))]))))
            (org-canvas-delete-all-rubrics)))
        (with-current-buffer (find-buffer-visiting org-file)
          (expect (org-map-entries
                   (lambda ()
                     (list (org-entry-get (point) "CANVAS_ID")
                           (org-entry-get (point) "CANVAS_CRITERION_ID")
                           (org-entry-get (point) "OUTCOME")))
                   nil 'file)
                  :to-equal '((nil nil nil) (nil nil "51479") (nil nil nil)))))))

  (it "clears CANVAS_CRITERION_ID under a rubric deleted at point"
    (with-test-api
      (with-current-buffer (org-canvas--find-file-noselect org-file)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
          (with-course-file org-file
            (org-canvas-delete-rubric-at-point)))
        (expect-api-called 'DELETE "rubrics/111")
        (expect (org-map-entries
                 (lambda ()
                   (list (org-entry-get (point) "CANVAS_ID")
                         (org-entry-get (point) "CANVAS_CRITERION_ID")))
                 nil 'file)
                :to-equal '((nil nil) (nil nil) (nil nil)))))))

(describe "org-canvas-delete-all-rubrics confirmation"
  (it "aborts when user declines"
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
      (expect (org-canvas-delete-all-rubrics) :to-throw 'user-error))))

;;;; Custom-rating Builds (new format: ratings come from criterion plist)

(describe "org-canvas--rubric-build-criteria point total"
  (it "returns the sum of all criterion points"
    ;; Guards the `(or (plist-get crit :points) 0)' accumulator: an `and'
    ;; there would make every criterion contribute 0 and the total wrong.
    (let* ((hash (make-hash-table :test 'equal))
           (criteria (list (test-rubric--criterion "Thesis" 20)
                           (test-rubric--criterion "Clarity" 10)))
           (total (org-canvas--rubric-build-criteria criteria hash)))
      (expect total :to-equal 30))))

(describe "org-canvas--rubric-build-criterion with rating list"
  (it "builds default 2-level ratings when ratings list is nil"
    (let ((crit (org-canvas--rubric-build-criterion
                 (test-rubric--criterion "Quality" 10) 0)))
      (let* ((obj (plist-get crit :obj))
             (ratings (gethash "ratings" obj)))
        (expect (gethash "0" ratings) :to-be-truthy)
        (expect (gethash "1" ratings) :to-be-truthy)
        (expect (gethash "2" ratings) :to-be nil)
        (expect (gethash "description" (gethash "0" ratings)) :to-equal "Full Marks")
        (expect (gethash "description" (gethash "1" ratings)) :to-equal "No Marks"))))

  (it "builds custom ratings from criterion :ratings"
    (let* ((cp (list :description "Quality" :points 10 :long-description ""
                     :outcome-link nil
                     :ratings '(("Excellent" 10 "") ("Good" 7 "") ("Poor" 0 ""))))
           (crit (org-canvas--rubric-build-criterion cp 0))
           (obj (plist-get crit :obj))
           (ratings (gethash "ratings" obj)))
      (expect (gethash "0" ratings) :to-be-truthy)
      (expect (gethash "1" ratings) :to-be-truthy)
      (expect (gethash "2" ratings) :to-be-truthy)
      (expect (gethash "description" (gethash "0" ratings)) :to-equal "Excellent")
      (expect (gethash "points" (gethash "0" ratings)) :to-equal 10)
      (expect (gethash "description" (gethash "1" ratings)) :to-equal "Good")
      (expect (gethash "points" (gethash "1" ratings)) :to-equal 7)
      (expect (gethash "description" (gethash "2" ratings)) :to-equal "Poor")
      (expect (gethash "points" (gethash "2" ratings)) :to-equal 0))))

(describe "org-canvas--rubric-build-payload with multi-level ratings"
  (it "builds criteria with default ratings when no ratings list"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "Quality" 10))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload))
           (criteria (gethash "criteria" rubric))
           (crit0 (gethash "0" criteria))
           (ratings (gethash "ratings" crit0)))
      (expect (gethash "description" (gethash "0" ratings)) :to-equal "Full Marks")))

  (it "builds criteria with custom ratings from plist :ratings"
    (let* ((cp (list :description "Quality" :points 10 :long-description ""
                     :outcome-link nil
                     :ratings '(("Excellent" 10 "") ("Good" 7 "") ("Poor" 0 ""))))
           (data (list :title "Test" :free-form nil :criteria (list cp)))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload))
           (criteria (gethash "criteria" rubric)))
      (expect (gethash "0" criteria) :to-be-truthy)
      (expect (gethash "1" criteria) :to-be nil)
      (let ((ratings (gethash "ratings" (gethash "0" criteria))))
        (expect (gethash "0" ratings) :to-be-truthy)
        (expect (gethash "1" ratings) :to-be-truthy)
        (expect (gethash "2" ratings) :to-be-truthy)
        (expect (gethash "description" (gethash "0" ratings)) :to-equal "Excellent"))))

  (it "round-trips parsed criteria through build-payload"
    (with-temp-org-buffer
     "* Test Rubric
:PROPERTIES:
:END:
** Code Quality :10pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Excellent | 10 | |
| Good | 7 | |
| Fair | 3 | |
| Poor | 0 | |
** Correctness :15pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 15 | |
| No Marks | 0 | |
"
     (org-back-to-heading)
     (let* ((data (org-canvas--rubric-parse-entry))
            (payload (org-canvas--rubric-build-payload data))
            (rubric (gethash "rubric" payload))
            (criteria (gethash "criteria" rubric)))
       (let* ((code-quality nil)
              (correctness nil))
         (maphash (lambda (_k v)
                    (cond
                     ((string= (gethash "description" v) "Code Quality")
                      (setq code-quality v))
                     ((string= (gethash "description" v) "Correctness")
                      (setq correctness v))))
                  criteria)
         (expect code-quality :to-be-truthy)
         (let ((ratings (gethash "ratings" code-quality)))
           (expect (gethash "0" ratings) :to-be-truthy)
           (expect (gethash "3" ratings) :to-be-truthy)
           (expect (gethash "description" (gethash "0" ratings)) :to-equal "Excellent"))
         (expect correctness :to-be-truthy)
         (let ((ratings (gethash "ratings" correctness)))
           (expect (gethash "description" (gethash "0" ratings)) :to-equal "Full Marks")))))))

(describe "org-canvas--rubric-sort-ratings"
  (it "sorts ratings by points descending"
    (let ((sorted (org-canvas--rubric-sort-ratings
                   '(((description . "Poor") (points . 0))
                     ((description . "Good") (points . 7))
                     ((description . "Excellent") (points . 10))))))
      (expect (alist-get 'description (nth 0 sorted)) :to-equal "Excellent")
      (expect (alist-get 'description (nth 1 sorted)) :to-equal "Good")
      (expect (alist-get 'description (nth 2 sorted)) :to-equal "Poor"))))

;;;; Outcome Links

(describe "org-canvas--rubric-build-criterion with outcome-link"
  (it "resolves outcome-link to learning_outcome_id"
    (let* ((temp-dir (make-temp-file "rubric-outcome-build" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir))
           (rubrics-file (expand-file-name "rubrics.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Skills\n** Python\n:PROPERTIES:\n:CANVAS_ID: 51479\n:END:\n"))
            (let ((org-canvas-rubrics-file rubrics-file)
                  (org-canvas-outcomes-file outcomes-file))
              (let* ((link (format "[[file:%s::*Python][Python]]" outcomes-file))
                     (cp (list :description "Quality" :points 10
                               :long-description "" :outcome-link link
                               :ratings nil))
                     (crit (org-canvas--rubric-build-criterion cp 0))
                     (obj (plist-get crit :obj)))
                (expect (gethash "learning_outcome_id" obj) :to-equal "51479"))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "omits learning_outcome_id when outcome-link is nil"
    (let ((crit (org-canvas--rubric-build-criterion
                 (test-rubric--criterion "Quality" 10) 0)))
      (let ((obj (plist-get crit :obj)))
        (expect (gethash "learning_outcome_id" obj) :to-be nil)))))

(describe "org-canvas--rubric-build-payload with outcome links"
  (it "resolves :outcome-link to learning_outcome_id"
    (let* ((temp-dir (make-temp-file "rubric-outcome-payload" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir))
           (rubrics-file (expand-file-name "rubrics.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Programming\n** Python Proficiency\n:PROPERTIES:\n:CANVAS_ID: 51479\n:END:\n"))
            (let ((org-canvas-rubrics-file rubrics-file)
                  (org-canvas-outcomes-file outcomes-file)
                  (org-canvas-course-id "99999"))
              (let* ((link (format "[[file:%s::*Python Proficiency][Python Proficiency]]" outcomes-file))
                     (data (list :title "Test" :free-form nil
                                 :criteria (list (list :description "Code Quality"
                                                       :points 10
                                                       :long-description ""
                                                       :outcome-link link
                                                       :ratings nil)
                                                 (test-rubric--criterion "Correctness" 10))))
                     (payload (org-canvas--rubric-build-payload data))
                     (rubric (gethash "rubric" payload))
                     (criteria (gethash "criteria" rubric))
                     (c0 (gethash "0" criteria))
                     (c1 (gethash "1" criteria)))
                (expect (gethash "learning_outcome_id" c0) :to-equal "51479")
                (expect (gethash "learning_outcome_id" c1) :to-be nil))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "handles criteria without outcome-link without errors"
    (let* ((data (list :title "Test" :free-form nil
                       :criteria (list (test-rubric--criterion "Quality" 10)
                                       (test-rubric--criterion "Format" 5))))
           (payload (org-canvas--rubric-build-payload data))
           (rubric (gethash "rubric" payload))
           (criteria (gethash "criteria" rubric))
           (c0 (gethash "0" criteria))
           (c1 (gethash "1" criteria)))
      (expect (gethash "learning_outcome_id" c0) :to-be nil)
      (expect (gethash "learning_outcome_id" c1) :to-be nil))))

;;;; Pull-side outcome handling

(describe "org-canvas--rubric-pull-item with outcome links"
  (it "emits OUTCOME property for criteria with learning_outcome_id"
    (let* ((temp-dir (make-temp-file "rubric-pull-outcome" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Skills\n** Python Proficiency\n:PROPERTIES:\n:CANVAS_ID: 51479\n:END:\n"))
            (let ((org-canvas-outcomes-file outcomes-file))
              (with-temp-org-buffer
               "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
               (org-back-to-heading)
               (let ((item '((id . 1) (title . "My Rubric")
                             (data . [((description . "Code Quality")
                                       (points . 10)
                                       (long_description . "")
                                       (learning_outcome_id . 51479)
                                       (ratings . [((description . "Full Marks") (points . 10))
                                                   ((description . "No Marks") (points . 0))]))
                                      ((description . "Correctness")
                                       (points . 10)
                                       (long_description . "")
                                       (ratings . [((description . "Full Marks") (points . 10))
                                                   ((description . "No Marks") (points . 0))]))]))))
                 (org-canvas--rubric-pull-item item (point))
                 (let ((content (buffer-string)))
                   (expect content :to-match ":OUTCOME:")
                   (expect content :to-match "Python Proficiency")
                   (expect content :to-match "^\\*\\* Code Quality[ \t]+:10pt:$")
                   (expect content :to-match "^\\*\\* Correctness[ \t]+:10pt:$"))))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "omits :OUTCOME: property when no learning_outcome_id"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (let ((item '((id . 1) (title . "My Rubric")
                   (data . [((description . "Quality")
                             (points . 10)
                             (long_description . "Well written")
                             (ratings . [((description . "Full Marks") (points . 10))
                                         ((description . "No Marks") (points . 0))]))]))))
       (org-canvas--rubric-pull-item item (point))
       (let ((content (buffer-string)))
         (expect content :not :to-match ":OUTCOME:")))))

  (it "falls back to outcome ID string when title not found"
    (let* ((temp-dir (make-temp-file "rubric-pull-nolookup" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Skills\n** Other Outcome\n:PROPERTIES:\n:CANVAS_ID: 999\n:END:\n"))
            (let ((org-canvas-outcomes-file outcomes-file))
              (with-temp-org-buffer
               "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
               (org-back-to-heading)
               (let ((item '((id . 1) (title . "My Rubric")
                             (data . [((description . "Quality")
                                       (points . 10)
                                       (long_description . "")
                                       (learning_outcome_id . 12345)
                                       (ratings . [((description . "Full Marks") (points . 10))]))]))))
                 (org-canvas--rubric-pull-item item (point))
                 (expect (buffer-string) :to-match "12345")))))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--rubric-outcome-title"
  (it "returns heading title for matching CANVAS_ID"
    (let* ((temp-dir (make-temp-file "outcome-title-test" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Group\n** My Outcome\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"))
            (let ((org-canvas-outcomes-file outcomes-file))
              (expect (org-canvas--rubric-outcome-title 42) :to-equal "My Outcome")))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "returns nil when CANVAS_ID not found"
    (let* ((temp-dir (make-temp-file "outcome-title-test" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Group\n** Other\n:PROPERTIES:\n:CANVAS_ID: 99\n:END:\n"))
            (let ((org-canvas-outcomes-file outcomes-file))
              (expect (org-canvas--rubric-outcome-title 42) :to-be nil)))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "returns nil when outcomes file does not exist"
    (let ((org-canvas-outcomes-file "/nonexistent/outcomes.org"))
      (expect (org-canvas--rubric-outcome-title 42) :to-be nil)))

  (it "handles string outcome-id"
    (let* ((temp-dir (make-temp-file "outcome-title-str" t))
           (outcomes-file (expand-file-name "outcomes.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file outcomes-file
              (insert "* Group\n** My Outcome\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"))
            (let ((org-canvas-outcomes-file outcomes-file))
              (expect (org-canvas--rubric-outcome-title "42") :to-equal "My Outcome")))
        (let ((buf (find-buffer-visiting outcomes-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--rubric-pull-emit-criterion HTML conversion"
  (it "converts HTML descriptions via html-to-org-inline"
    (cl-letf (((symbol-function 'org-canvas--html-to-org-inline)
               (lambda (html) (concat "C:" html))))
      (with-temp-buffer
        (let ((c '((description . "<b>Bold</b>") (points . 5)
                   (long_description . "<em>Italic</em>")
                   (ratings . [])))) ; no ratings list
          (org-canvas--rubric-pull-emit-criterion c)
          (expect (buffer-string) :to-match "C:<b>Bold</b>")
          (expect (buffer-string) :to-match "C:<em>Italic</em>")))))

  (it "converts HTML rating descriptions via html-to-org-inline"
    (cl-letf (((symbol-function 'org-canvas--html-to-org-inline)
               (lambda (html) (concat "R:" html)))
              ((symbol-function 'org-canvas--rubric-sort-ratings)
               (lambda (r) (append r nil))))
      (with-temp-buffer
        (let ((c '((description . "D") (points . 5) (long_description . "")
                   (ratings . [((description . "<i>Good</i>") (points . 5))]))))
          (org-canvas--rubric-pull-emit-criterion c)
          (expect (buffer-string) :to-match "R:<i>Good</i>"))))))

;;;; Delete at Point

(describe "org-canvas-delete-rubric-at-point"
  (it "deletes rubric and clears properties"
    (with-test-api
      (with-temp-org-buffer
       "* Test
:PROPERTIES:
:CANVAS_ID: 42
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (org-canvas-delete-rubric-at-point)
         (expect-api-called 'DELETE "rubrics/42")
         (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
         (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

  (it "errors when no CANVAS_ID"
    (with-temp-org-buffer
     "* New
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (expect (org-canvas-delete-rubric-at-point) :to-throw 'user-error))))


(describe "rubric pull reads the registry (issue #135)"
  (it "writes FREE_FORM_CRITERION_COMMENTS from Canvas's field"
    (with-pull-property-test #'org-canvas--rubric-pull-item
      '((id . 1) (title . "R") (free_form_criterion_comments . t) (data . []))
      "FREE_FORM_CRITERION_COMMENTS" :to-equal "true")))

(describe "org-canvas--rubric-format-points"
  (it "formats nil, non-numbers, whole and fractional numbers"
    (expect (org-canvas--rubric-format-points nil) :to-equal "0")
    (expect (org-canvas--rubric-format-points "5") :to-equal "5")
    (expect (org-canvas--rubric-format-points 5.0) :to-equal "5")
    (expect (org-canvas--rubric-format-points 2.5) :to-equal "2.5")))

;;;; Reading a Rubric Back (issue #567)

(describe "org-canvas--rubric-link-source (issue #567)"
  (it "resolves against `default-directory' in a buffer visiting no file"
    (let ((dir (file-name-as-directory (make-temp-file "rubric-read-" t)))
          (default-directory default-directory))
      (unwind-protect
          (progn
            (setq default-directory dir)
            (with-temp-file (expand-file-name "rubrics.org" dir)
              (insert "* Python Basics\n:PROPERTIES:\n:CANVAS_ID: 900\n:END:\n"
                      "** Sources :5pt:\n| Rating | Points |\n|--------+--------|\n"
                      "| Full   | 5 |\n| None   | 0 |\n"))
            (let ((org-canvas-rubrics-file (expand-file-name "rubrics.org" dir)))
              (with-temp-buffer
                (org-mode)
                (insert "* Lab\n:PROPERTIES:\n"
                        ":RUBRIC_LINK: [[file:rubrics.org::*Python Basics][Python Basics]]\n"
                        ":END:\n")
                (goto-char (point-min))
                (let ((summary (org-canvas--rubric-summary-at-property
                                (point) "RUBRIC_LINK")))
                  (expect (plist-get summary :id) :to-equal "900")
                  (expect (plist-get summary :title) :to-equal "Python Basics")
                  (expect (plist-get summary :criteria-count) :to-equal 1)
                  (expect (plist-get summary :points) :to-equal 5)))))
        (delete-directory dir t))))

  (it "yields nil for a heading in a file that is not rubrics.org"
    (let* ((dir (file-name-as-directory (make-temp-file "rubric-read-" t)))
           (rubrics (expand-file-name "rubrics.org" dir))
           (default-directory dir))
      (unwind-protect
          (progn
            (with-temp-file rubrics
              (insert "* Python Basics\n:PROPERTIES:\n:CANVAS_ID: 900\n:END:\n"
                      "** Sources :5pt:\n| Rating | Points |\n|--------+--------|\n"
                      "| Full   | 5 |\n| None   | 0 |\n"))
            (with-temp-file (expand-file-name "assignments.org" dir)
              (insert "* Lab 4\n:PROPERTIES:\n:CANVAS_ID: 63\n:END:\n"))
            (let ((org-canvas-rubrics-file rubrics))
              (with-temp-buffer
                (org-mode)
                (insert "* Lab\n:PROPERTIES:\n"
                        ":RUBRIC_LINK: [[file:assignments.org::*Lab 4][Lab 4]]\n"
                        ":END:\n")
                (goto-char (point-min))
                (expect (org-canvas--rubric-summary-at-property
                         (point) "RUBRIC_LINK")
                        :to-be nil))))
        (dolist (f (list rubrics (expand-file-name "assignments.org" dir)))
          (let ((buf (find-buffer-visiting f))) (when buf (kill-buffer buf))))
        (delete-directory dir t)))))

;;;; Decided spec changes (issue #689)

(describe "a criterion's long description without a ratings table (issue #689)"
  (it "reads the text under a criterion with no table as its long description"
    (with-temp-org-buffer
     "* Rubric
:PROPERTIES:
:END:
** Thesis :5pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _1
:END:
States a clear, arguable thesis.
** Clarity :3pt:
Reads easily.
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 3 | |
"
     (org-back-to-heading)
     (let* ((data (org-canvas--rubric-parse-entry))
            (criteria (plist-get data :criteria)))
       (expect (mapcar (lambda (c) (plist-get c :long-description)) criteria)
               :to-equal '("States a clear, arguable thesis." "Reads easily.")))))

  (it "sends that text with the default ratings"
    (with-org-canvas-test-config
      (with-temp-org-buffer
       "* Rubric
** Thesis :5pt:
States a clear, arguable thesis.
"
       (org-back-to-heading)
       (let* ((payload (org-canvas--rubric-build-payload
                        (org-canvas--rubric-parse-entry)))
              (crit (gethash "0" (gethash "criteria" (gethash "rubric" payload)))))
         (expect (gethash "long_description" crit)
                 :to-equal "States a clear, arguable thesis.")
         (expect (gethash "description" (gethash "0" (gethash "ratings" crit)))
                 :to-equal "Full Marks")))))

  (it "stops at a heading under the criterion"
    (with-temp-org-buffer
     "* Rubric
** Thesis :5pt:
Arguable.
*** Notes to self
Not part of it.
"
     (org-back-to-heading)
     (let ((c0 (car (plist-get (org-canvas--rubric-parse-entry) :criteria))))
       (expect (plist-get c0 :long-description) :to-equal "Arguable."))))

  (it "is empty for a criterion with no text"
    (with-temp-org-buffer
     "* Rubric
** Thesis :5pt:
** Clarity :3pt:
"
     (org-back-to-heading)
     (expect (mapcar (lambda (c) (plist-get c :long-description))
                     (plist-get (org-canvas--rubric-parse-entry) :criteria))
             :to-equal '("" "")))))

(describe "org-canvas--rubric-outcome-id (issue #689)"
  (it "sends a bare numeric OUTCOME as learning_outcome_id"
    (let* ((crit (org-canvas--rubric-build-criterion
                  (test-rubric--criterion "Quality" 10 :outcome-link " 51479 ") 0))
           (obj (plist-get crit :obj)))
      (expect (gethash "learning_outcome_id" obj) :to-equal "51479")))

  (it "sends no learning_outcome_id for text that is neither a link nor an id"
    (let* ((crit (org-canvas--rubric-build-criterion
                  (test-rubric--criterion "Quality" 10 :outcome-link "Python 3") 0))
           (obj (plist-get crit :obj)))
      (expect (gethash "learning_outcome_id" obj) :to-be nil)))

  (it "names no outcome for an empty or absent value"
    (expect (org-canvas--rubric-outcome-id nil) :to-be nil)
    (expect (org-canvas--rubric-outcome-id "  ") :to-be nil)))

(defvar test-rubric--689-calls nil
  "The (METHOD . URL) of each request a #689 delete spec sent, newest first.")

(defun test-rubric--689-handler (associations)
  "Answer a rubric read with ASSOCIATIONS, recording each request."
  (lambda (method url &rest _)
    (push (cons method url) test-rubric--689-calls)
    (when (eq method 'GET)
      `((id . 42) (title . "Essay Rubric") (associations . ,associations)))))

(defun test-rubric--689-at-rubric (thunk)
  "Run THUNK at a stamped rubric heading in a temp Org buffer."
  (with-temp-org-buffer
   "* Essay Rubric
:PROPERTIES:
:CANVAS_ID: 42
:END:
** Thesis :5pt:
:PROPERTIES:
:CANVAS_CRITERION_ID: _1
:END:
"
   (goto-char (point-min))
   (funcall thunk)))

(describe "org-canvas-delete-rubric-at-point and assignments (issue #689)"
  (before-each (setq test-rubric--689-calls nil))

  (it "refuses a rubric an assignment grades with, naming the assignments"
    (with-test-api-handler
        (test-rubric--689-handler
         [((association_type . "Course") (association_id . 1))
          ((association_type . "Assignment") (association_id . 501))
          ((association_type . "Assignment") (association_id . 502))])
      (test-rubric--689-at-rubric
       (lambda ()
         (let ((asked nil) (err nil))
           (cl-letf (((symbol-function 'y-or-n-p)
                      (lambda (_) (setq asked t) t)))
             (condition-case e
                 (org-canvas-delete-rubric-at-point)
               (user-error (setq err (error-message-string e)))))
           (expect err :to-match "assignment 501, assignment 502")
           (expect err :to-match "prefix argument")
           (expect asked :to-be nil)
           (expect (assq 'DELETE test-rubric--689-calls) :to-be nil)
           (expect (cdr (assq 'GET test-rubric--689-calls)) :to-match "rubrics/42")
           (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42"))))))

  (it "deletes it under a prefix argument"
    (with-test-api-handler
        (test-rubric--689-handler
         [((association_type . "Assignment") (association_id . 501))])
      (test-rubric--689-at-rubric
       (lambda ()
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
           (expect (org-canvas-delete-rubric-at-point t) :to-equal 'deleted))
         (expect (cdr (assq 'DELETE test-rubric--689-calls)) :to-match "rubrics/42")
         (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)))))

  (it "deletes a rubric only its course association holds"
    (with-test-api-handler
        (test-rubric--689-handler
         [((association_type . "Course") (association_id . 1))])
      (test-rubric--689-at-rubric
       (lambda ()
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
           (expect (org-canvas-delete-rubric-at-point) :to-equal 'deleted))
         (expect (cdr (assq 'DELETE test-rubric--689-calls)) :to-match "rubrics/42")))))

  (it "reads nothing under a dry run"
    (with-test-api-handler
        (test-rubric--689-handler
         [((association_type . "Assignment") (association_id . 501))])
      (test-rubric--689-at-rubric
       (lambda ()
         (let ((org-canvas--dry-run t))
           (expect (org-canvas-delete-rubric-at-point) :to-equal 'dry-run))
         (expect test-rubric--689-calls :to-be nil))))))

;;;; Detaching a rubric from one assignment (issue #683)

(defconst test-rubric--683-heading
  "#+LAST_SYNCED: [2026-12-01 Tue 00:00]
* Presentation Day
:PROPERTIES:
:CANVAS_ID: 501
:POINTS:   0.0
:CANVAS_UPDATED_AT: 2026-12-01T00:00:00Z
:END:
"
  "An assignment heading whose rubric was dropped from the file.")

(defun test-rubric--683-handler (associations &rest overrides)
  "Answer a detach's requests, the rubric listing ASSOCIATIONS.
OVERRIDES is a plist: :assignment replaces the assignment read,
:put signals instead of answering when it is `fail', :untitled
leaves the rubric read without a title, and :writable
checks each request as the transport does."
  (lambda (method url &rest _)
    (when (plist-get overrides :writable)
      (org-canvas--check-writable method))
    (cond
     ((and (eq method 'GET) (string-match-p "assignments/501\\'" url))
      (if (plist-member overrides :assignment)
          (plist-get overrides :assignment)
        '((id . 501) (name . "Presentation Day")
          (updated_at . "2026-12-01T00:00:00Z")
          (rubric_settings (id . 42) (title . "Talk Rubric")))))
     ((and (eq method 'GET) (string-match-p "rubrics/42\\'" url))
      (if (plist-get overrides :untitled)
          `((id . 42) (associations . ,associations))
        `((id . 42) (title . "Talk Rubric") (associations . ,associations))))
     ((eq method 'DELETE) '((id . 900)))
     ((eq method 'PUT)
      (when (eq (plist-get overrides :put) 'fail)
        (error "HTTP 500 on the PUT"))
      '((id . 501) (updated_at . "2026-12-15T10:00:00Z")
        (points_possible . 0.0))))))

(defconst test-rubric--683-two-assignments
  [((id . 7) (association_type . "Course") (association_id . 1))
   ((id . 900) (association_type . "Assignment") (association_id . 501))
   ((id . 901) (association_type . "Assignment") (association_id . 502))]
  "The rubric's associations: the course, this assignment and another.")

(defun test-rubric--683-writes ()
  "Return the (METHOD URL DATA) of every non-GET request sent, oldest first."
  (mapcar (lambda (call) (list (nth 0 call) (nth 1 call) (nth 2 call)))
          (seq-remove (lambda (call) (eq (car call) 'GET))
                      (reverse test-org-canvas-api-calls))))

(defmacro test-rubric--683-at-heading (content &rest body)
  "Run BODY at the assignment heading of a file holding CONTENT."
  (declare (indent 1))
  `(with-temp-org-buffer ,content
     (re-search-forward "^\\* ")
     (beginning-of-line)
     ,@body))

(defun test-rubric--683-expect-refusal (associations)
  "Expect a detach to refuse, asking and sending nothing, for ASSOCIATIONS."
  (with-test-api-handler (test-rubric--683-handler associations)
    (test-rubric--683-at-heading test-rubric--683-heading
      (let ((asked nil))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) t)))
          (expect (org-canvas-detach-rubric-at-point) :to-throw 'user-error))
        (expect asked :to-be nil)
        (expect (test-rubric--683-writes) :to-be nil)))))

(describe "org-canvas-detach-rubric-at-point (issue #683)"

  (it "deletes this assignment's association by its own id, then puts POINTS back"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading test-rubric--683-heading
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
          (expect (org-canvas-detach-rubric-at-point) :to-equal 'detached))
        (let ((writes (test-rubric--683-writes)))
          (expect (length writes) :to-equal 2)
          (expect (nth 0 (nth 0 writes)) :to-equal 'DELETE)
          (expect (nth 1 (nth 0 writes)) :to-match "rubric_associations/900\\'")
          (expect (nth 0 (nth 1 writes)) :to-equal 'PUT)
          (expect (nth 1 (nth 1 writes)) :to-match "assignments/501\\'")
          (expect (gethash "points_possible"
                           (gethash "assignment" (nth 2 (nth 1 writes))))
                  :to-equal 0.0)))))

  (it "stamps the heading from the reply to the points, as a push would"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((org-canvas-delete-confirmed t))
          (org-canvas-detach-rubric-at-point))
        (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                :to-equal "2026-12-15T10:00:00Z")
        (expect (org-entry-get (point) "CANVAS_ID") :to-equal "501")
        (expect (buffer-modified-p) :to-be nil)
        (goto-char (point-min))
        (expect (buffer-substring (point) (line-end-position))
                :not :to-equal "#+LAST_SYNCED: [2026-12-01 Tue 00:00]"))))

  (it "leaves the stamp alone when the heading did not agree with Canvas"
    (with-test-api-handler
        (test-rubric--683-handler
         test-rubric--683-two-assignments
         :assignment '((id . 501) (updated_at . "2026-12-10T00:00:00Z")
                       (rubric_settings (id . 42))))
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((org-canvas-delete-confirmed t))
          (expect (org-canvas-detach-rubric-at-point) :to-equal 'detached))
        (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                :to-equal "2026-12-01T00:00:00Z"))))

  (it "refuses and sends nothing when no association is this assignment's"
    (test-rubric--683-expect-refusal
     [((id . 901) (association_type . "Assignment") (association_id . 502))]))

  (it "refuses and sends nothing when several are this assignment's"
    (test-rubric--683-expect-refusal
     [((id . 900) (association_type . "Assignment") (association_id . 501))
      ((id . 903) (association_type . "Assignment") (association_id . 501))]))

  (it "refuses and sends nothing when the rubric read carries no associations"
    (test-rubric--683-expect-refusal nil))

  (it "refuses and sends nothing when this assignment's association has no id"
    (test-rubric--683-expect-refusal
     [((association_type . "Assignment") (association_id . 501))]))

  (it "names an untitled rubric by its id in the refusal"
    (with-test-api-handler (test-rubric--683-handler nil :untitled t)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((err nil))
          (condition-case e (org-canvas-detach-rubric-at-point)
            (user-error (setq err (error-message-string e))))
          (expect err :to-match "rubric 42.* lists 0 associations")))))

  (it "refuses when Canvas attaches no rubric"
    (with-test-api-handler
        (test-rubric--683-handler nil :assignment '((id . 501) (name . "Presentation Day")))
      (test-rubric--683-at-heading test-rubric--683-heading
        (expect (org-canvas-detach-rubric-at-point) :to-throw 'user-error)
        (expect (test-rubric--683-writes) :to-be nil))))

  (it "refuses when the assignment cannot be read"
    (with-test-api-handler
        (lambda (method url &rest _)
          (when (string-match-p "assignments/501\\'" url)
            (error "HTTP 500 on %s" method)))
      (test-rubric--683-at-heading test-rubric--683-heading
        (expect (org-canvas-detach-rubric-at-point) :to-throw 'user-error)
        (expect (test-rubric--683-writes) :to-be nil))))

  (it "refuses a heading without POINTS or CANVAS_ID before reading anything"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading "* Presentation Day\n:PROPERTIES:\n:CANVAS_ID: 501\n:END:\n"
        (expect (org-canvas-detach-rubric-at-point) :to-throw 'user-error))
      (test-rubric--683-at-heading "* Presentation Day\n:PROPERTIES:\n:POINTS: 5\n:END:\n"
        (expect (org-canvas-detach-rubric-at-point) :to-throw 'user-error))
      (expect test-org-canvas-api-calls :to-be nil)))

  (it "reads, asks nothing, sends nothing and writes nothing under a dry run"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((org-canvas--dry-run t)
              (before (buffer-string)))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (_) (error "A dry run must not ask"))))
            (expect (org-canvas-detach-rubric-at-point) :to-equal 'dry-run))
          (expect (test-rubric--683-writes) :to-be nil)
          (expect (buffer-string) :to-equal before)))))

  (it "says Canvas will delete a rubric no other assignment uses (issue #758)"
    (let ((only [((id . 7) (association_type . "Course") (association_id . 1))
                 ((id . 900) (association_type . "Assignment") (association_id . 501))])
          (asked nil) (logged nil) (shown nil))
      (with-test-api-handler (test-rubric--683-handler only)
        (test-rubric--683-at-heading test-rubric--683-heading
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (q) (setq asked q) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (when fmt (push (apply #'format fmt args) shown))))
                    ((symbol-function 'org-canvas--log-warning)
                     (lambda (_ fmt &rest args) (push (apply #'format fmt args) logged))))
            (let ((org-canvas--dry-run t))
              (org-canvas-detach-rubric-at-point))
            (expect (car shown) :to-match "Canvas will delete the rubric; nothing sent")
            (expect (org-canvas-detach-rubric-at-point) :to-equal 'detached))
          (expect asked :to-match "Canvas will delete the rubric\\? \\'")
          (expect (string-join shown "\n") :to-match "Canvas deletes the rubric, see the log")
          (expect (string-join logged "\n") :to-match "remove the CANVAS_ID of its heading")))))

  (it "says nothing of a delete while another assignment uses the rubric (issue #758)"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((asked nil))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (q) (setq asked q) nil)))
            (org-canvas-detach-rubric-at-point))
          (expect asked :to-equal "Detach rubric 'Talk Rubric' from 'Presentation Day' on Canvas? ")))))

  (it "sends nothing when the question is declined"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading test-rubric--683-heading
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
          (expect (org-canvas-detach-rubric-at-point) :to-equal 'declined))
        (expect (test-rubric--683-writes) :to-be nil))))

  (it "is refused at the transport on a read-only course, leaving the heading alone"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments
                                                     :writable t)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((org-canvas-read-only t)
              (org-canvas-delete-confirmed t)
              (before (buffer-string)))
          (cl-letf (((symbol-function 'message) #'ignore))
            (expect (org-canvas-detach-rubric-at-point) :to-be nil))
          (expect (cl-find 'PUT test-org-canvas-api-calls :key #'car) :to-be nil)
          (expect (buffer-string) :to-equal before)))))

  (it "is refused by a write allowlist that does not name the file, before any read"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((org-canvas-write-allowlist '("pages.org"))
              (org-canvas-delete-confirmed t))
          (expect (org-canvas-detach-rubric-at-point)
                  :to-throw 'org-canvas-write-scope-error))
        (expect test-org-canvas-api-calls :to-be nil))))

  (it "says the points were not put back when their PUT fails, and stamps nothing"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments
                                                     :put 'fail)
      (test-rubric--683-at-heading test-rubric--683-heading
        (let ((org-canvas-delete-confirmed t) (shown nil))
          (cl-letf (((symbol-function 'org-canvas--user-message)
                     (lambda (fmt &rest args) (push (apply #'format fmt args) shown))))
            (expect (org-canvas-detach-rubric-at-point) :to-be nil))
          (expect (car shown) :to-match "points were not put back")
          (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                  :to-equal "2026-12-01T00:00:00Z")))))

  (it "warns that a heading still writing RUBRIC_LINK gets the rubric back on its next push"
    (with-test-api-handler (test-rubric--683-handler test-rubric--683-two-assignments)
      (test-rubric--683-at-heading
          (replace-regexp-in-string
           ":END:" ":RUBRIC_LINK: [[file:rubrics.org::*Talk Rubric][Talk Rubric]]\n:END:"
           test-rubric--683-heading)
        (let ((org-canvas--dry-run t) (warned nil))
          (cl-letf (((symbol-function 'org-canvas--log-warning)
                     (lambda (_logger fmt &rest args)
                       (push (apply #'format fmt args) warned))))
            (org-canvas-detach-rubric-at-point))
          (expect (car warned) :to-match "next push attaches the rubric again"))))))

;;;; Direct tests for the spec's gaps (issue #725)

(defun test-725-rv--live-rubric ()
  "Return `test-rubric--live' with no assignment grading with it."
  (assq-delete-all 'associations (copy-tree test-rubric--live)))

(defun test-725-rv--rubric-responder (live)
  "Return a responder answering reads and writes of LIVE, a rubric."
  (lambda (method url)
    (cond ((memq method '(PUT POST)) `((rubric . ,live)))
          ((string-match-p "rubrics/[0-9]+\\'" url) live)
          ((string-match-p "rubrics\\'" url) (vector live))
          (t nil))))

(defmacro test-725-rv--with-rubrics-file (org &rest body)
  "Run BODY in a course whose rubrics.org holds ORG, conflict detection on.
The file's #+LAST_SYNCED baseline is long past, so a rubric that
reported a time it changed would be newer than it."
  (declare (indent 1))
  `(with-test-course (dir :files (list (cons "rubrics.org"
                                             (concat "#+LAST_SYNCED: 2000-01-01T00:00:00Z\n"
                                                     ,org))))
     (with-org-canvas-test-config
       (with-sync-test-env
         (let ((org-canvas-detect-conflicts t)
               (org-canvas-conflict-strategy 'skip))
           ,@body)))))

(defun test-725-rv--rubrics-text ()
  "Return the text of rubrics.org as it stands on disk."
  (with-temp-buffer
    (insert-file-contents org-canvas-rubrics-file)
    (buffer-string)))

(describe "a rubric heading's HIDE_SCORE_TOTAL (RUB-05)"
  (it "is never sent by a push"
    (test-725-rv--with-rubrics-file
        (concat "* Essay Rubric\n:PROPERTIES:\n:HIDE_SCORE_TOTAL: true\n:END:\n"
                "** Thesis :3pt:\n| Rating | Points | Description |\n"
                "|--------+--------+-------------|\n| Full Marks | 3 | |\n")
      (test-rubric--with-recording-api
          (test-725-rv--rubric-responder (test-725-rv--live-rubric))
        (org-canvas-sync-rubrics)
        (let ((post (cl-find 'POST calls :key #'car)))
          (expect post :to-be-truthy)
          (expect (json-encode (nth 2 post)) :to-match "\"title\":\"Essay Rubric\"")
          (expect (json-encode (nth 2 post)) :not :to-match "hide_score_total"))))))

(describe "a rubric update with conflict detection on (RUB-09)"
  (it "is sent, never stopped as a conflict, and writes no CANVAS_UPDATED_AT"
    (test-725-rv--with-rubrics-file test-rubric--closer-org
      (test-rubric--with-recording-api
          (test-725-rv--rubric-responder (test-725-rv--live-rubric))
        (org-canvas-sync-rubrics)
        (expect (cl-find-if (lambda (c) (and (eq (car c) 'PUT)
                                             (string-match-p "rubrics/138462\\'" (cadr c))))
                            calls)
                :to-be-truthy)
        (let ((text (test-725-rv--rubrics-text)))
          (expect text :to-match ":PAYLOAD_HASH: ")
          (expect text :not :to-match "CANVAS_UPDATED_AT"))))))

(describe "a rubric's payload hash and its criterion ids (RUB-14)"
  (it "is the same on the run after the push stamped the ids, so that run skips it"
    (test-725-rv--with-rubrics-file test-rubric--closer-org
      (let ((responder (test-725-rv--rubric-responder (test-725-rv--live-rubric)))
            first-hash)
        (test-rubric--with-recording-api responder
          (org-canvas-sync-rubrics)
          (expect (cl-find 'PUT calls :key #'car) :to-be-truthy))
        (let ((text (test-725-rv--rubrics-text)))
          (expect text :to-match ":CANVAS_CRITERION_ID: _100")
          (expect text :to-match ":CANVAS_CRITERION_ID: _200")
          (string-match ":PAYLOAD_HASH: \\(.+\\)" text)
          (setq first-hash (match-string 1 text)))
        (test-rubric--with-recording-api responder
          (org-canvas-sync-rubrics)
          (expect (cl-remove 'GET calls :key #'car) :to-equal nil))
        (let ((text (test-725-rv--rubrics-text)))
          (string-match ":PAYLOAD_HASH: \\(.+\\)" text)
          (expect (match-string 1 text) :to-equal first-hash))))))

(describe "a rubric pull replaces the criteria wholesale (RUB-27)"
  (it "empties the body when the reply carries an empty criteria list"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
Keep this body
** Local :1pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 1 | |
"
     (org-back-to-heading)
     (org-canvas--rubric-pull-item '((id . 1) (title . "My Rubric") (data . [])) (point))
     (expect (buffer-string) :not :to-match "Keep this body")
     (expect (buffer-string) :not :to-match "\\*\\* Local")))

  (it "drops a local criterion heading Canvas does not list"
    (with-temp-org-buffer
     "* My Rubric
:PROPERTIES:
:CANVAS_ID: 1
:END:
** Local only :1pt:
| Rating | Points | Description |
|--------+--------+-------------|
| Full Marks | 1 | |
"
     (org-back-to-heading)
     (org-canvas--rubric-pull-item
      '((id . 1) (title . "My Rubric")
        (data . [((id . "_100") (description . "Thesis") (points . 3)
                  (ratings . [((id . "_101") (description . "Full Marks") (points . 3))]))]))
      (point))
     (expect (buffer-string) :to-match "^\\*\\* Thesis :3pt:$")
     (expect (buffer-string) :not :to-match "Local only"))))

;;; org-canvas-rubrics-test.el ends here
