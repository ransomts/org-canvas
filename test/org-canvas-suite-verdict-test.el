;;; org-canvas-suite-verdict-test.el --- Tests for the pre-push hook's verdict  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `scripts/suite-verdict.sh' decides whether the pre-push hook lets a
;; push through.  It has to block whenever it cannot tell.

;;; Code:

(require 'buttercup)
(require 'test-helper)

(defconst test-suite-verdict--script
  (expand-file-name "../scripts/suite-verdict.sh"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The script under test.")

(defun test-suite-verdict--run (log status)
  "Return (EXIT . OUTPUT) of the verdict on text LOG and exit STATUS."
  (let ((file (make-temp-file "suite-verdict" nil ".log")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region log nil file nil 'silent))
          (with-temp-buffer
            (let ((exit (call-process "bash" nil t nil test-suite-verdict--script
                                      "Emacs 29" file status)))
              (cons exit (buffer-string)))))
      (delete-file file))))

(describe "scripts/suite-verdict.sh"
  (it "passes a run with no failure and exit 0"
    (let ((run (test-suite-verdict--run
                "Synced 3, 0 failed\nRan 12 out of 14 specs, 0 failed, in 1.0s.\n" "0")))
      (expect (car run) :to-equal 0)
      (expect (cdr run) :to-equal "")))

  (it "blocks a failing run and names the count"
    (let ((run (test-suite-verdict--run "Ran 12 specs, 3 failed, in 1.0s.\n" "1")))
      (expect (car run) :to-equal 1)
      (expect (cdr run) :to-match "BLOCKED: 3 test(s) failed on Emacs 29")))

  (it "blocks a failing run whose log holds null bytes"
    (let ((run (test-suite-verdict--run
                "a spec printed \0\0 this\nRan 12 specs, 249 failed, in 1.0s.\n" "1")))
      (expect (car run) :to-equal 1)
      (expect (cdr run) :to-match "BLOCKED: 249 test(s) failed")))

  (it "blocks a run that printed no tally, whatever its exit status"
    (let ((run (test-suite-verdict--run "Synced 3, 0 failed\n" "0")))
      (expect (car run) :to-equal 1)
      (expect (cdr run) :to-match "no test tally")))

  (it "blocks a run that exited non-zero, or left no status, with no failed spec"
    (dolist (status '("1" ""))
      (let ((run (test-suite-verdict--run "Ran 12 specs, 0 failed, in 1.0s.\n" status)))
        (expect (car run) :to-equal 1)
        (expect (cdr run) :to-match "although no test failed")))))

(provide 'org-canvas-suite-verdict-test)
;;; org-canvas-suite-verdict-test.el ends here
