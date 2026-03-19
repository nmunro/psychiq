(in-package :cl-user)
(defpackage psychiq.coder
  (:use #:cl)
  (:import-from #:com.inuoe.jzon
                #:with-writer*
                #:with-object*
                #:write-key*
                #:write-value*
                #:parse)
  (:export #:encode-object
           #:decode-object))
(in-package :psychiq.coder)

(defun %jzon->alist (value)
  (etypecase value
    (hash-table
     (let (result)
       (maphash (lambda (k v) (push (cons k (%jzon->alist v)) result)) value)
       (sort result #'string< :key #'car)))
    (string value)
    (vector (map 'list #'%jzon->alist value))
    (t value)))

(defun encode-object (object)
  (with-output-to-string (s)
    (with-writer* (:stream s)
      (with-object*
        (dolist (pair object)
          (write-key* (car pair))
          (write-value* (cdr pair)))))))

(defun decode-object (payload)
  (%jzon->alist (parse payload)))
