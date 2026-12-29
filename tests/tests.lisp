(in-package #:clifff/tests)

(defun tests--write-file (pathname content)
  "Write CONTENT to PATHNAME for a native integration fixture."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname
                          :direction         :output
                          :if-exists         :supersede
                          :if-does-not-exist :create
                          :external-format   :utf-8)
    (write-string content stream))
  nil)

(defun tests--unit-tests ()
  "Exercise ABI declarations, validation, and deterministic presentation."
  (test-assert (= *create-options-version* 2)
               "the binding declares create-options ABI version 2")
  (test-assert (= (cffi:foreign-type-size '(:struct clifff::fff-result)) 32)
               "the result envelope matches the x86-64 C ABI")
  (test-assert
   (= (cffi:foreign-type-size '(:struct clifff::fff-create-options)) 88)
   "the create options match version 2 of the x86-64 C ABI")
  (test-assert
   (signals clifff-error
     (make-engine :library-path    #P"/missing/libfff_c.so"
                  :base-path       #P"/missing/workspace/"
                  :cache-directory #P"/tmp/clifff/"))
   "engine construction rejects a missing workspace")
  (let ((rendered
          (render-file-result
           (list :kind          ':files
                 :items         (list (list :path       "src/example.lisp"
                                            :git-status "clean"
                                            :size       42
                                            :frecency   0
                                            :binary-p   nil))
                 :count         1
                 :total-matched 2
                 :total-files   7
                 :page          0
                 :page-size     1
                 :next-page     1))))
    (test-assert (and (search "src/example.lisp" rendered)
                      (search "next-page: 1" rendered))
                 "file results render paths and pagination"))
  (let ((rendered
          (render-content-result
           (list :kind                 ':content
                 :matches
                 (list (list :path           "src/example.lisp"
                             :git-status     "clean"
                             :line-content   "needle"
                             :line-number    2
                             :column         1
                             :context-before '("before")
                             :context-after  '("after")
                             :fuzzy-score    nil
                             :definition-p   t
                             :binary-p       nil))
                 :count                1
                 :searched             1
                 :eligible             1
                 :total-files          1
                 :next-file-offset     0
                 :regex-fallback-error nil))))
    (test-assert
     (and (search "src/example.lisp:2:1" rendered)
          (search "before" rendered)
          (search "needle" rendered)
          (search "after" rendered)
          (search "1 match;" rendered))
     "content results render location and context")
    (test-assert
     (search "3 matches;"
             (render-content-result
              (list :kind ':content :matches nil :count 3 :searched 1 :eligible 1
                    :total-files 1 :next-file-offset 0 :regex-fallback-error nil)))
     "several content matches are counted in plural")
    (test-assert
     (search "per-file limit of 2 matches reached in: src/a.lisp, src/b.lisp"
             (render-content-result
              (list :kind ':content :matches nil :count 4 :searched 2 :eligible 2
                    :total-files 2 :next-file-offset 0 :regex-fallback-error nil
                    :maximum-matches-per-file 2
                    :truncated-paths          '("src/a.lisp" "src/b.lisp"))))
     "files cut off by the per-file limit are named"))
  (test-assert
   (and (string= (clifff::structured--location-glob "dir,one/") "**/dir\\,one/**")
        (string= (clifff::structured--location-glob "a}b/file.lisp") "**/a\\}b/file.lisp"))
   "literal location alternatives escape brace-glob punctuation")
  (dolist (paths (list nil (list "dir [one]/λ.lisp" (format nil "next-page:~%file.txt"))))
    (let ((result (list :kind ':files :items (mapcar (lambda (path) (list :path path)) paths)
                        :next-page (and paths 1))))
      (tests--call-with-functions
       (list (cons 'clifff:engine-search-files
                   (lambda (engine query &key page-size)
                     (declare (ignore engine))
                     (test-assert (and (string= query "file") (= page-size 2))
                                  "structured file dispatch forwards search arguments")
                     result)))
       (lambda ()
         (let* ((content  (clifff::worker--dispatch
                           nil '(:clifff-request :operation :structured-files
                                 :arguments ("file" :page-size 2))))
                (response (list :clifff-response :version clifff::*worker-protocol-version*
                                :id 7 :status ':ok :content content))
                (encoded  (with-output-to-string (stream)
                            (clifff::worker--write-form stream response)))
                (decoded  (with-input-from-string (stream encoded)
                            (clifff::worker--read-form stream))))
           (test-assert (clifff::worker--response-p decoded 7)
                        "structured file responses survive the worker reader and validator")
           (test-assert (equal (getf (rest decoded) :content) result)
                        "paths and pagination survive worker transport without presentation parsing"))))))
  nil)

(defun tests--library-location ()
  "Exercise locating a pinned library through its manifest."
  (let* ((directory (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "clifff-library-~D/" (random most-positive-fixnum))
                                      (uiop:temporary-directory))))
         (library   (merge-pathnames (fff-library-file-name) directory)))
    (unwind-protect
         (progn
           (test-assert (signals clifff-error (fff-library-locate directory "abc"))
                        "a missing library is refused")
           (tests--write-file library "binary")
           (test-assert (and (not (fff-library-current-p library "abc"))
                             (signals clifff-error (fff-library-locate directory "abc")))
                        "a library without a manifest is not current")
           (fff-library-write-manifest library "abc")
           (test-assert (and (fff-library-current-p library "abc")
                             (equal (fff-library-locate directory "abc") (truename library)))
                        "a library whose manifest records the commit is located")
           (test-assert (signals clifff-error (fff-library-locate directory "def"))
                        "a library built from another commit is refused")
           (let ((static (merge-pathnames "libfff_c.a" directory))
                 (source (merge-pathnames "replacement" directory)))
             (test-assert (not (fff-library-current-p library "abc" :required-artifacts (list static)))
                          "a current shared library does not satisfy a missing static artifact")
             (tests--write-file source "archive")
             (clifff:fff-library-publish source static)
             (test-assert (and (fff-library-current-p library "abc" :required-artifacts (list static))
                               (string= (uiop:read-file-string static) "archive"))
                          "artifact publication satisfies the complete installed set")
             (test-assert (signals error
                            (clifff:fff-library-publish (merge-pathnames "missing" directory) static))
                          "a missing publication source signals a failure")
             (test-assert (string= (uiop:read-file-string static) "archive")
                          "failed publication preserves the prior artifact"))
           (test-assert (equal (fff-library-locate directory "def" :override library)
                               (truename library))
                        "an override library is trusted without a manifest"))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))
  nil)

(defun tests--database-reset-tests ()
  "Verify cache recovery preserves lockfiles and discards rebuildable state."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames
                (format nil "clifff-reset-tests-~D-~D/"
                        (get-universal-time) (random most-positive-fixnum))
                (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (clifff::worker--reset-databases root)
           (test-assert (not (probe-file root))
                        "resetting absent databases does not create a cache")
           (dolist (name '("frecency/" "history/"))
             (let ((directory (merge-pathnames name root)))
               (tests--write-file (merge-pathnames "lock.mdb" directory) "lock identity")
               (tests--write-file (merge-pathnames "data.mdb" directory) "dead data")
               (tests--write-file (merge-pathnames "sentinel" directory) "dead marker")
               (tests--write-file (merge-pathnames "nested/payload" directory) "dead payload")))
           (clifff::worker--reset-databases root)
           (dolist (name '("frecency/" "history/"))
             (let ((directory (merge-pathnames name root)))
               (test-assert
                (string= (uiop:read-file-string (merge-pathnames "lock.mdb" directory))
                         "lock identity")
                "reset preserves the native lockfile contents")
               (test-assert
                (and (not (probe-file (merge-pathnames "data.mdb" directory)))
                     (not (probe-file (merge-pathnames "sentinel" directory)))
                     (not (probe-file (merge-pathnames "nested/" directory))))
                "reset discards database payload, markers and nested cache state")))
           (clifff::worker--reset-databases root)
           (test-assert (probe-file (merge-pathnames "history/lock.mdb" root))
                        "reset is repeatable before the replacement helper opens"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  nil)

(defun tests--native-tests (library)
  "Exercise native search operations through LIBRARY."
  (let ((root
          (uiop:ensure-directory-pathname
           (merge-pathnames
            (format nil "clifff-tests-~D-~D/"
                    (get-universal-time)
                    (random most-positive-fixnum))
            (uiop:temporary-directory))))
        (engine nil))
    (unwind-protect
         (progn
           (tests--write-file
            (merge-pathnames "src/example.lisp" root)
            (format nil "before~%CLIFFF_PRIMARY~%after~%"))
           (tests--write-file
            (merge-pathnames "docs/example.org" root)
            (format nil "CLIFFF_SECONDARY~%"))
           (tests--write-file
            (merge-pathnames "docs/repeated.org" root)
            (format nil "CLIFFF_REPEATED one~%CLIFFF_REPEATED two~%CLIFFF_REPEATED three~%"))
           (tests--write-file (merge-pathnames "src/literal.lisp" root)
                              (format nil "*CLIFFF-VAR*~%shared-token~%"))
           (tests--write-file (merge-pathnames "docs/literal.org" root)
                              (format nil "*CLIFFF-VAR*~%shared-token~%"))
           (tests--write-file (merge-pathnames "other/excluded.txt" root)
                              (format nil "*CLIFFF-VAR*~%shared-token~%"))
           (tests--write-file (merge-pathnames "src/unicode.lisp" root) "žluťoučký")
           (setf engine
                 (make-engine :library-path library
                              :base-path    root
                              :cache-directory
                              (merge-pathnames "cache/" root)))
           (test-assert (= (getf (engine-search-content engine "žluťoučký") :count) 1)
                        "native query strings preserve UTF-8 text")
           (let ((files (engine-search-files engine "example" :page-size 20)))
             (test-assert
              (find "src/example.lisp" (getf files :items)
                    :key  (lambda (item) (getf item :path))
                    :test #'string=)
              "native file search returns relative paths"))
           (let ((content
                   (engine-search-content engine "CLIFFF_PRIMARY"
                                          :context-lines 1)))
             (test-assert
              (and (= (getf content :count) 1)
                   (equal (getf (first (getf content :matches)) :context-before)
                          '("before"))
                   (equal (getf (first (getf content :matches)) :context-after)
                          '("after")))
              "native content search copies matching context"))
           (let ((content
                   (engine-search-multi-content
                    engine
                    '("CLIFFF_PRIMARY" "CLIFFF_SECONDARY")
                    :constraints "*.lisp")))
             (test-assert
              (and (= (getf content :count) 1)
                   (string= (getf (first (getf content :matches)) :path)
                            "src/example.lisp"))
              "native multi-search applies file constraints"))
           (flet ((paths (result)
                    (sort (mapcar (lambda (match) (getf match :path))
                                  (getf result :matches)) #'string<)))
             (test-assert
              (equal (paths (clifff:engine-search-structured-content
                             engine "*CLIFFF-VAR*" :constraints "src/ docs/ !other/"))
                     '("docs/literal.org" "src/literal.lisp"))
              "structured content preserves literal Lisp names and alternative directories")
             (test-assert
              (equal (paths (clifff:engine-search-structured-content
                             engine "*CLIFFF-VAR* src/"))
                     '("src/literal.lisp"))
              "inline path filters preserve a literal Lisp name")
             (dolist (case '(("src/ docs/ !docs/" ("src/literal.lisp"))
                             ("*.lisp src/ docs/" ("src/literal.lisp"))))
               (dolist (operation '(clifff:engine-search-structured-content
                                    clifff:engine-search-structured-multi-content))
                 (test-assert
                  (equal (paths (funcall operation engine
                                         (if (eq operation 'clifff:engine-search-structured-content)
                                             "shared-token" '("shared-token"))
                                         :constraints (first case)))
                         (second case))
                  "other filters narrow alternative locations in both content modes")))
             (test-assert
              (equal (paths (clifff:engine-search-structured-multi-content
                             engine '("shared-token")
                             :constraints "src/literal.lisp docs/literal.org !other/"))
                     '("docs/literal.org" "src/literal.lisp"))
              "structured multi-content selects alternative file paths")
             (multiple-value-bind (result note)
                 (clifff:engine-search-structured-content
                  engine "shared-token" :constraints "missing.lisp src/")
               (test-assert (and (= (getf result :count) 1) (search "missing.lisp" note))
                            "a missing path is reported while other locations are searched"))
             (test-assert
              (signals clifff-error
                (clifff:engine-search-structured-content engine "shared-token"
                                                         :constraints "missing.lisp"))
              "a missing sole path signals an error")
             (dolist (operation '(:structured-content :structured-multi-content))
               (let ((text (clifff::worker--dispatch
                            engine (list :clifff-request :operation operation
                                         :arguments
                                         (list (if (eq operation :structured-content)
                                                   "shared-token" '("shared-token"))
                                               :constraints "missing.lisp src/")))))
                 (test-assert (and (search "src/literal.lisp" text)
                                   (search "Note:" text) (search "missing.lisp" text))
                              "structured worker renders results and missing-path note"))))
           (dolist (search
                    (list (lambda (limit)
                            (engine-search-content engine "CLIFFF_REPEATED"
                                                   :maximum-matches-per-file limit))
                          (lambda (limit)
                            (engine-search-multi-content
                             engine '("CLIFFF_REPEATED")
                             :maximum-matches-per-file limit))))
             (let ((cut   (funcall search 2))
                   (whole (funcall search 3)))
               (test-assert
                (and (= (getf cut :count) 2)
                     (equal (getf cut :truncated-paths) '("docs/repeated.org"))
                     (= (getf whole :count) 3)
                     (null (getf whole :truncated-paths)))
                "a file over the per-file limit keeps the limit and is reported")))
           (flet ((file-count (glob)
                    (clifff::worker--dispatch
                     engine (list :clifff-request :operation :file-count
                                                  :arguments (list glob)))))
             (test-assert
              (and (string= (file-count "**/src/example.lisp") "1")
                   (string= (file-count "**/missing/example.lisp") "0")
                   (string= (file-count "**/{src,docs}/example.*") "2"))
              "the worker counts the indexed files a glob matches")))
      (when engine
        (engine-close engine))
      (uiop:delete-directory-tree root
                                  :validate          t
                                  :if-does-not-exist :ignore)))
  nil)

(defun run-tests ()
  "Run clifff tests, including native integration when configured."
  (setf *test-count* 0)
  (tests--unit-tests)
  (tests--library-location)
  (tests--database-reset-tests)
  (tests--input-validation)
  (tests--provisional-handle)
  (tests--search-without-deadline)
  (tests--grep-overflow)
  (tests--worker-shutdown)
  (tests--ownership-framing)
  (let ((library (uiop:getenv "CLIFFF_LIBRARY")))
    (when (and library (plusp (length library)))
      (tests--native-tests (pathname library))
      (tests--worker-lifecycle (pathname library))))
  (format t "~&~:D clifff tests passed.~%" *test-count*)
  nil)
