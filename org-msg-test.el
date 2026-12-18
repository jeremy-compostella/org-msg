(require 'org-msg)

(ert-deftest org-msg-test-css-parsing ()
  "Test css list to string and back is consistant."
  (let* ((css-list   (org-msg-load-css))
	 (css-string  (org-msg-css-to-string))
	 (css-string-list (with-temp-buffer
			   (insert css-string)
			   (org-msg-css-to-list))))
  (should (equal (car css-list) (car css-string-list)))
  (should (equal css-list css-string-list))))

(ert-deftest org-msg-test-css-1 ()
  "Simple css prop to string test."
  (should (equal (org-msg-props-to-style
		  '((color . "red")
		    (background . "blue")))
		 "color:red;background:blue;")))

(defun org-msg-test--img-src (src)
  "Return the IMG SRC org-msg yields for an HTML message with SRC."
  (with-temp-buffer
    (insert (format "<html><body><img src=\"%s\"></body></html>" src))
    (let ((xml (org-msg-html-buffer-to-xml temporary-file-directory))
	  (found nil))
      (org-msg-xml-walk xml (lambda (node)
			      (when (eq (car node) 'img)
				(setq found (cdr (assq 'src (cadr node)))))))
      found)))

(ert-deftest org-msg-test-img-empty-src ()
  "An empty IMG SRC is not resolved to the base directory."
  (cl-letf (((symbol-function 'y-or-n-p)
	     (lambda (&rest _) (error "Unexpected prompt"))))
    (should (equal (org-msg-test--img-src "") ""))))

(ert-deftest org-msg-test-img-directory-src ()
  "An IMG SRC naming a directory is reported as a missing image."
  (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
    (should-error (org-msg-test--img-src ".")
		  :type 'error :exclude-subtypes t)))

(ert-deftest org-msg-test-img-relative-src ()
  "A relative IMG SRC naming a file is made absolute."
  (let ((file (make-temp-file "org-msg-test" nil ".png")))
    (unwind-protect
	(should (equal (org-msg-test--img-src (file-name-nondirectory file))
		       file))
      (delete-file file))))
