;;;; pathnames.lisp --- Unix and logical pathname components and translations
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Logical parser and wildcard capture/substitution adapted from Miser
;;;; src/pathnames/{pathnames,wild}.lisp. See MISER-LICENSE.

(defclass pathname ()
  ((text :initarg :text :reader sxcl--path-text)
   (components :initarg :components :initform nil :reader sxcl--path-components)))

(defclass logical-pathname (pathname) ())

(defmethod make-load-form ((path pathname) &optional environment)
  ;; A logical literal must survive loading with no translations installed.
  (make-load-form-saving-slots path :environment environment))

(defvar *sxcl-logical-hosts* nil)

(defun sxcl--logical-host-entry (host)
  (and host (assoc host *sxcl-logical-hosts* :test #'string-equal)))

(defun sxcl--path-component (pieces)
  "Return the component whose pattern is the list PIECES."
  (cond ((null pieces) "")
        ((and (stringp (first pieces)) (null (rest pieces))) (first pieces))
        ((equal pieces '(:multi-char-wild)) ':wild)
        (t pieces)))

(defun sxcl--path-name-component (chars start end literal native)
  "Return the component that the characters of CHARS from START to END name, in
which * and ? are wildcards unless NATIVE or their indices are in LITERAL."
  (cond (native (subseq chars start end))
        (t (let ((pieces '())
                 (run start))
             (flet ((flush (index)
                      (when (> index run)
                        (push (subseq chars run index) pieces))))
               (do ((index start (+ index 1)))
                   ((>= index end) (flush end))
                 (let ((character (char chars index)))
                   (when (and (or (char= character #\*) (char= character #\?))
                              (not (member index literal)))
                     (flush index)
                     (let ((wild (cond ((char= character #\*) ':multi-char-wild)
                                       (t ':single-char-wild))))
                       (unless (and (eq wild ':multi-char-wild)
                                    (eq (first pieces) ':multi-char-wild))
                         (push wild pieces)))
                     (setq run (+ index 1))))))
             (sxcl--path-component (nreverse pieces))))))

(defun sxcl--path-logical-word (string start end directory)
  "Return the component of the word of a logical namestring STRING from START to
END, a directory component if DIRECTORY."
  (cond ((and directory (= (- end start) 2) (string= string "**" :start1 start :end1 end))
         ':wild-inferiors)
        (t (sxcl--path-name-component (string-upcase (subseq string start end)) 0 (- end start) '() nil))))

(defun sxcl--path-logical-version (string start end)
  (cond ((string= string "*" :start1 start :end1 end) ':wild)
        ((string-equal string "NEWEST" :start1 start :end1 end) ':newest)
        ((and (< start end) (every 'digit-char-p (subseq string start end)))
         (let ((v (parse-integer string :start start :end end)))
           (if (plusp v) v :invalid)))
        (t ':invalid)))

(defun sxcl--path-logical-directory (string start end)
  "Return the directory of the logical namestring STRING whose directory part,
ending with a semicolon, is from START to END."
  (let ((relative (char= (char string start) #\;))
        (components '())
        (word (cond ((char= (char string start) #\;) (+ start 1)) (t start))))
    (do ((i word (+ i 1)))
        ((>= i end))
      (when (char= (char string i) #\;)
        (when (> i word)
          (push (sxcl--path-logical-word string word i t) components))
        (setq word (+ i 1))))
    (cons (cond (relative ':relative) (t ':absolute)) (nreverse components))))

(defun sxcl--path-parse-logical (string start end host)
  "Return the logical pathname of the logical namestring STRING from START to
END, on HOST unless it names its host, or NIL if it is not one."
  (let* ((colon (position #\: string :start start :end end))
         (entry (cond (colon (sxcl--logical-host-entry (subseq string start colon)))
                      (t (sxcl--logical-host-entry host)))))
    (cond ((null entry) nil)
          (t (let* ((index (cond (colon (+ colon 1)) (t start)))
                    (semicolon (position #\; string :start index :end end :from-end t))
                    (file (cond (semicolon (+ semicolon 1)) (t index)))
                    (dots (let ((dots '()))
                            (do ((i file (+ i 1)))
                                ((>= i end) (nreverse dots))
                              (when (char= (char string i) #\.)
                                (push i dots)))))
                    (version (and (second dots)
                                  (sxcl--path-logical-version string (+ (second dots) 1) end))))
               (cond ((or (cddr dots) (eq version ':invalid)
                          (notevery (lambda (character)
                                      (or (alphanumericp character) (find character "-*;.")))
                                    (subseq string index end)))
                      nil)
                     (t (sxcl--make-pathname-from-components
                         (car entry) ':unspecific
                         (cond (semicolon (sxcl--path-logical-directory string index (+ semicolon 1)))
                               (t (list ':absolute)))
                         (and (> (or (first dots) end) file)
                              (sxcl--path-logical-word string file (or (first dots) end) nil))
                         (and (first dots)
                              (sxcl--path-logical-word string (+ (first dots) 1) (or (second dots) end) nil))
                         version))))))))

(defun sxcl--path-write-component (component stream escape)
  "Write the name, type, or directory component COMPONENT to STREAM, escaping
wildcard characters if ESCAPE."
  (cond ((eq component ':wild) (write-char #\* stream))
        ((eq component ':wild-inferiors) (write-string "**" stream))
        ((member component '(:up :back)) (write-string ".." stream))
        ((stringp component)
         (cond (escape
                (dotimes (i (length component))
                  (let ((character (char component i)))
                    (when (find character "*?\\")
                      (write-char #\\ stream))
                    (write-char character stream))))
               (t (write-string component stream))))
        (t (dolist (piece component)
             (case piece
               ((:multi-char-wild) (write-char #\* stream))
               ((:single-char-wild) (write-char #\? stream))
               (otherwise (sxcl--path-write-component piece stream escape)))))))

(defun sxcl--wild-component-p (component)
  "True if COMPONENT is a wildcard or a pattern containing wildcards."
  (or (eq component ':wild) (eq component ':wild-inferiors) (consp component)))


(defun sxcl--flip-case (component)
  (cond ((consp component) (mapcar #'sxcl--flip-case component))
        ((not (stringp component)) component)
        ((string= component (string-downcase component)) (string-upcase component))
        ((string= component (string-upcase component)) (string-downcase component))
        (t component)))

(defun sxcl--component-text (part)
  (cond ((stringp part) part)
        ((null part) "")
        ((eq part :wild) "*")
        ((eq part :wild-inferiors) "**")
        ((member part '(:up :back)) "..")
        ((consp part) (with-output-to-string (s) (sxcl--path-write-component part s nil)))
        (t (error "Invalid pathname component ~S" part))))

(defun sxcl--directory-text (directory logical)
  (let ((text (case (first directory)
                (:absolute (if logical "" "/"))
                (:relative (if logical ";" (if (cdr directory) "" "./")))
                ((nil) "")
                (otherwise (error "Invalid pathname directory ~S" directory)))))
    (let ((previous (first directory)))
      (dolist (part (cdr directory) text)
        (when (and (memq previous '(:absolute :wild-inferiors)) (memq part '(:up :back)))
          (error 'file-error :pathname (pathname text) :reason "Invalid parent component"))
        (setq previous part text (concat text (sxcl--component-text part) (if logical ";" "/")))))))

(defun sxcl--make-pathname-from-components (host device directory name type version)
  (when (and device (not (eq device :unspecific))) (error "Invalid device ~S" device))
  (when host
    (setq name (sxcl--canonical-part name t :local)
          type (sxcl--canonical-part type t :local)
          directory (sxcl--canonical-part directory t :local)))
  (let* ((dir (sxcl--directory-text directory host))
         (file (concat (sxcl--component-text name)
                       (if (or type (and host version)) "." "")
                       (sxcl--component-text type)
                       (cond ((or (null host) (null version)) "")
                             ((eq version :newest) ".NEWEST")
                             ((eq version :wild) ".*")
                             ((and (integerp version) (plusp version))
                              (concat "." (write-to-string version :base 10 :radix nil)))
                             (t (error "Invalid pathname version ~S" version)))))
         (text (concat (if host (concat host ":") "") dir file)))
    (make-instance (if host 'logical-pathname 'pathname) :text text
                   :components (vector host directory name type
                                       version))))

(defun pathnamep (object) (typep object 'pathname))

(defun sxcl--parse-path (text host)
  (or (and *sxcl-logical-hosts* (sxcl--path-parse-logical text 0 (length text) host))
      (make-instance 'pathname :text
                     (if (and (>= (length text) 2) (string= text "~/" :end1 2))
                         (concat (elisp:file-name-as-directory (elisp:expand-file-name "~"))
                                 (subseq text 2))
                       (copy-seq text)))))

(defun pathname (designator)
  (cond ((pathnamep designator) designator)
        ((stringp designator) (sxcl--parse-path (sxcl--sequence-value designator) nil))
        ((typep designator 'file-stream) (sxcl--stream-path designator))
        (t (error 'type-error :datum designator :expected-type '(or pathname string file-stream)))))

(defun logical-pathname (path)
  (let ((p (pathname path)))
    (if (typep p 'logical-pathname) p
      (error 'type-error :datum path :expected-type 'logical-pathname))))

(defun namestring (path) (copy-seq (sxcl--path-text (pathname path))))

(defun pathname-host (path &key case)
  (declare (ignore case))
  (let ((parts (sxcl--path-components (pathname path))))
    (and parts (aref parts 0))))

(defun host-namestring (path) (or (pathname-host path) ""))

(defun pathname-device (path &key case)
  (declare (ignore case))
  (when (pathname-host path) :unspecific))

(defun file-namestring (path)
  (let* ((p (pathname path)) (text (sxcl--path-text p)))
    (if (pathname-host p)
        (subseq text (1+ (or (position #\; text :from-end t) (position #\: text))))
      (elisp:file-name-nondirectory text))))

(defun directory-namestring (path)
  (let* ((p (pathname path)) (host (pathname-host p)))
    (if host (sxcl--directory-text (aref (sxcl--path-components p) 1) t)
      (or (elisp:file-name-directory (sxcl--path-text p)) ""))))

(defun sxcl--type-dot (name)
  (let ((i (position #\. name :from-end t)))
    ;; A leading dot is part of a Unix filename, except for the
    ;; wildcard type of a nameless pattern.
    (and i (or (plusp i) (string= name ".*")) (not (string= name "..")) i)))

(defun sxcl--path-part (part)
  (sxcl--path-name-component part 0 (length part) nil nil))

(defun sxcl--unix-directory (p)
  (let ((dir (directory-namestring p)))
    (unless (zerop (length dir))
      (let ((parts (list (if (char= (aref dir 0) #\/) :absolute :relative))))
        (dolist (part (elisp:split-string dir "/"))
          (unless (or (string= part "") (string= part "."))
            (push (cond ((string= part "..") :up)
                        ((string= part "**") :wild-inferiors)
                        (t (sxcl--path-part part))) parts)))
        (nreverse parts)))))

(defun sxcl--path-field (path index style)
  (let* ((p (pathname path)) (parts (sxcl--path-components p))
         (value (cond (parts (aref parts index))
                      ((= index 1) (sxcl--unix-directory p))
                      (t (let* ((file (file-namestring p)) (dot (sxcl--type-dot file)))
                           (cond ((= index 2)
                                  (unless (or (zerop (length file)) (eql dot 0))
                                    (sxcl--path-part (subseq file 0 dot))))
                                 (dot (sxcl--path-part (subseq file (1+ dot))))))))))
    (ecase style
      (:local value)
      (:common (if (and parts (aref parts 0)) value (sxcl--flip-case value))))))

(defun sxcl--same-pattern-p (a b)
  (and (equal (pathname-directory a) (pathname-directory b))
       (equal (pathname-name a) (pathname-name b))
       (equal (pathname-type a) (pathname-type b))))

(defun pathname-directory (path &key (case :local)) (sxcl--path-field path 1 case))
(defun pathname-name (path &key (case :local)) (sxcl--path-field path 2 case))
(defun pathname-type (path &key (case :local)) (sxcl--path-field path 3 case))
(defun pathname-version (path)
  (let* ((p (pathname path)) (parts (sxcl--path-components p)))
    (if parts (aref parts 4) (and (pathname-name p) :newest))))

;; Resolve an empty default against the caller's buffer directory at use time.
(defparameter *default-pathname-defaults* (pathname ""))

(defun parse-namestring (thing &optional host (defaults *default-pathname-defaults*)
                              &key (start 0) end junk-allowed)
  (let* ((string (stringp thing)) (end (if string (or end (length thing)) start))
         (nul (and string (position (code-char 0) thing :start start :end end)))
         (p (if string
                (sxcl--parse-path (subseq thing start (or nul end))
                                  (or host (and defaults (pathname-host defaults))))
              (pathname thing))))
    (when (and nul (not junk-allowed)) (error 'parse-error))
    (if (and host (not (and (pathname-host p) (string-equal host (pathname-host p)))))
        (if junk-allowed (values nil start) (error 'parse-error))
      (values p (or nul end)))))

(defun sxcl--canonical-part (part logical style)
  ;; Native filenames use the active string, including displacement and fill pointer.
  (when (and (stringp part) (sxcl--array-header part))
    (setq part (sxcl--sequence-value part)))
  (cond ((consp part) (mapcar (lambda (x) (sxcl--canonical-part x logical style)) part))
        ((not (stringp part)) part)
        ((or (find #\/ part) (find (code-char 0) part)) (error "Invalid pathname part ~S" part))
        (logical (string-upcase part))
        (t (ecase style (:common (sxcl--flip-case part)) (:local part)))))

(defun make-pathname (&key (host nil hostp) device
                           (directory nil dirp) (name nil namep) (type nil typep)
                           (version nil versionp) defaults (case :local))
  (unless hostp (setq host (and defaults (pathname-host defaults))))
  (when (and host (not (sxcl--logical-host-entry host))) (error "Unknown logical host ~A" host))
  (unless (or (member version '(nil :newest :unspecific :wild))
              (and (integerp version) (plusp version)))
    (error "Invalid pathname version ~S" version))
  (let* ((host (and host (string-upcase host)))
         (dir (cond ((not dirp) (and defaults (pathname-directory defaults)))
                    ((eq directory :wild) '(:absolute :wild-inferiors))
                    ((stringp directory) (list :absolute directory)) (t directory))))
    (sxcl--make-pathname-from-components
     host device (or (sxcl--canonical-part dir host (if dirp case :local)) (and host '(:absolute)))
     (if namep (sxcl--canonical-part name host case) (and defaults (pathname-name defaults)))
     (if typep (sxcl--canonical-part type host case) (and defaults (pathname-type defaults)))
     (if versionp version (and defaults (pathname-version defaults))))))

(defun merge-pathnames (path &optional (defaults *default-pathname-defaults*) (version :newest))
  (let* ((default (pathname defaults))
         (p (if (and (stringp path) (pathname-host default))
                (parse-namestring path nil default) (pathname path)))
         (host (pathname-host p))
         (same (equal host (pathname-host default)))
         (name (or (pathname-name p) (and same (pathname-name default))))
         (type (or (pathname-type p) (and same (pathname-type default)))))
    ;; Merging is a component operation. Only file access resolves
    ;; a relative result against the editor's current directory.
    (let ((dir (pathname-directory p))
          (base (and same (pathname-directory default))))
      (sxcl--make-pathname-from-components
       host nil (cond ((not dir) base)
                      ((and base (eq (first dir) :relative))
                       (append base (rest dir)))
                      (t dir))
       name type (or (pathname-version p)
                     (and same (not (pathname-name p)) (pathname-version default))
                     version)))))

(defun enough-namestring (path &optional (defaults *default-pathname-defaults*))
  (if (or (pathname-host path) (pathname-host defaults))
      (let ((text (namestring path)) (base (concat (host-namestring defaults) ":" (directory-namestring defaults))))
        (if (and (<= (length base) (length text)) (string= base text :end2 (length base)))
            (concat ";" (subseq text (length base))) text))
    (let ((base (directory-namestring (merge-pathnames defaults))))
      (elisp:file-relative-name (namestring (merge-pathnames path defaults)) base))))

(defun user-homedir-pathname (&optional host)
  (unless (or (null host) (eq host :unspecific))
    (error "Only local Unix pathnames are supported"))
  (pathname (elisp:file-name-as-directory (elisp:expand-file-name "~"))))

(defun wild-pathname-p (pathname &optional field-key)
  "True if PATHNAME, or its component FIELD-KEY if it is given, is wild."
  (let ((pathname (pathname pathname)))
    (flet ((wild-field-p (key)
             (case key
               ((:host) (sxcl--wild-component-p (pathname-host pathname)))
               ((:device) (sxcl--wild-component-p (pathname-device pathname)))
               ((:directory) (some 'sxcl--wild-component-p (pathname-directory pathname)))
               ((:name) (sxcl--wild-component-p (pathname-name pathname)))
               ((:type) (sxcl--wild-component-p (pathname-type pathname)))
               ((:version) (sxcl--wild-component-p (pathname-version pathname)))
               (otherwise (error 'type-error :datum key
                                             :expected-type '(member :host :device :directory
                                                              :name :type :version nil))))))
      (cond (field-key (and (wild-field-p field-key) t))
            (t (and (some #'wild-field-p '(:host :device :directory :name :type :version)) t))))))

;;;; Matching

(defun sxcl--path-match-pieces (pieces string start)
  "Match the pattern PIECES against STRING from START, and return the list of the
strings that its wildcards matched, or :FAIL."
  (let ((piece (first pieces)))
    (cond ((null pieces) (cond ((= start (length string)) '()) (t ':fail)))
          ((stringp piece)
           (let ((end (+ start (length piece))))
             (cond ((and (<= end (length string)) (string= piece string :start2 start :end2 end))
                    (sxcl--path-match-pieces (rest pieces) string end))
                   (t ':fail))))
          ((eq piece ':single-char-wild)
           (let ((rest (cond ((< start (length string)) (sxcl--path-match-pieces (rest pieces) string (1+ start)))
                             (t ':fail))))
             (cond ((eq rest ':fail) ':fail)
                   (t (cons (subseq string start (1+ start)) rest)))))
          (t (do ((end start (1+ end)))
                 ((> end (length string)) ':fail)
               (let ((rest (sxcl--path-match-pieces (rest pieces) string end)))
                 (unless (eq rest ':fail)
                   (return (cons (subseq string start end) rest)))))))))

(defun sxcl--path-match-component (wild component)
  "Match the component WILD against COMPONENT, and return the captures, or :FAIL.
A missing WILD matches anything."
  (cond ((or (null wild) (eq wild ':wild)) (list component))
        ((consp wild)
         (cond ((stringp component) (sxcl--path-match-pieces wild component 0))
               (t ':fail)))
        ((and (stringp wild) (stringp component) (string= wild component)) '())
        ((eql wild component) '())
        (t ':fail)))

(defun sxcl--component-match-p (wild component)
  "True if the pathname component COMPONENT matches the component WILD."
  (not (eq (sxcl--path-match-component wild component) ':fail)))

(defun sxcl--path-match-directory (wild components)
  "Match the directory components WILD against COMPONENTS, and return the
captures, or :FAIL."
  (cond ((null wild) (cond ((null components) '()) (t ':fail)))
        ((eq (first wild) ':wild-inferiors)
         (do ((count 0 (1+ count)))
             ((> count (length components)) ':fail)
           (let ((rest (sxcl--path-match-directory (rest wild) (nthcdr count components))))
             (unless (eq rest ':fail)
               (return (cons (subseq components 0 count) rest))))))
        ((null components) ':fail)
        (t (let ((captures (sxcl--path-match-component (first wild) (first components))))
             (cond ((eq captures ':fail) ':fail)
                   (t (let ((rest (sxcl--path-match-directory (rest wild) (rest components))))
                        (cond ((eq rest ':fail) ':fail)
                              (t (append captures rest))))))))))

(defun sxcl--path-directory-captures (wild directory)
  "Return the captures of matching the directory WILD against DIRECTORY, or
:FAIL. A missing WILD matches any directory, whose components are captured."
  (cond ((null wild) (list (rest directory)))
        ((not (eq (first wild) (or (first directory) ':relative))) ':fail)
        (t (sxcl--path-match-directory (rest wild) (rest directory)))))

(defun sxcl--path-version-match-p (wild version)
  (or (member wild '(nil :wild)) (eql wild version)
      (and (eq wild ':newest) (null version))))

(defun pathname-match-p (pathname wildcard)
  "True if PATHNAME matches WILDCARD, whose missing components match anything."
  (let ((pathname (pathname pathname))
        (wildcard (pathname wildcard)))
    (flet ((match-p (wild component)
             (sxcl--component-match-p wild component)))
      (and (or (member (pathname-host wildcard) '(nil :wild))
               (equalp (pathname-host wildcard) (pathname-host pathname)))
           (match-p (pathname-device wildcard) (pathname-device pathname))
           (not (eq (sxcl--path-directory-captures (pathname-directory wildcard)
                                         (pathname-directory pathname))
                    ':fail))
           (match-p (pathname-name wildcard) (pathname-name pathname))
           (match-p (pathname-type wildcard) (pathname-type pathname))
           (sxcl--path-version-match-p (pathname-version wildcard) (pathname-version pathname))))))

;;;; Translating

(defun sxcl--path-fill-pieces (pieces captures)
  "Return the string of the pattern PIECES with its wildcards replaced by the
strings CAPTURES in order, and the captures left over."
  (values (with-output-to-string (out)
            (dolist (piece pieces)
              (cond ((stringp piece) (write-string piece out))
                    (t (let ((capture (pop captures)))
                         (cond ((stringp capture) (write-string capture out))
                               ((consp capture)
                                (dolist (part capture) (princ part out)))))))))
          captures))

(defun sxcl--path-flip (component flip)
  "Return COMPONENT, in the other case if FLIP."
  (cond (flip (sxcl--flip-case component))
        (t component)))

(defun sxcl--path-translate-component (source from to flip)
  "Return the component of TO with its wildcards replaced by what FROM matched in
SOURCE, or SOURCE's component if TO is missing or :WILD. What is taken from
SOURCE is in the other case if FLIP."
  (let ((captures (sxcl--path-match-component from source)))
    (cond ((eq captures ':fail) (error "~S does not match ~S." source from))
          ((member to '(nil :wild)) (sxcl--path-flip source flip))
          ((consp to) (values (sxcl--path-fill-pieces to (sxcl--path-flip captures flip))))
          (t to))))

(defun sxcl--path-translate-directory (source from to flip)
  (let ((captures (sxcl--path-directory-captures from source))
        (result '()))
    (cond ((eq captures ':fail) (error "The directory ~S does not match ~S." source from))
          ((null to) (sxcl--path-flip source flip))
          (t (setq captures (sxcl--path-flip captures flip))
             (dolist (component (rest to) (cons (first to) (nreverse result)))
               (cond ((eq component ':wild-inferiors)
                      (let ((capture (pop captures)))
                        (dolist (piece (cond ((listp capture) capture) (t (list capture))))
                          (push piece result))))
                     ((eq component ':wild)
                      (let ((capture (pop captures)))
                        (cond ((consp capture) (dolist (piece capture) (push piece result)))
                              (capture (push capture result)))))
                     ((consp component)
                      (multiple-value-bind (string rest) (sxcl--path-fill-pieces component captures)
                        (push string result)
                        (setq captures rest)))
                     (t (push component result))))))))

(defun translate-pathname (source from-wildcard to-wildcard &key)
  "Return TO-WILDCARD with its wildcards and missing components replaced by the
parts of SOURCE that FROM-WILDCARD's wildcards and missing components matched."
  (let* ((source (pathname source))
         (from (pathname from-wildcard))
         (to (pathname to-wildcard))
         (flip (not (eq (stringp (pathname-host source)) (stringp (pathname-host to))))))
    (unless (and (equal (pathname-host source) (pathname-host from))
                 (sxcl--path-version-match-p (pathname-version from) (pathname-version source)))
      (error "~S does not match ~S" source from))
    (flet ((field (accessor)
             (sxcl--path-translate-component (funcall accessor source) (funcall accessor from)
                                   (funcall accessor to) flip)))
      (sxcl--make-pathname-from-components
       (pathname-host to)
       (let ((device (pathname-device to)))
         (cond ((not (member device '(nil :wild))) device)
               ((eq (pathname-device source) ':unspecific) nil)
               (t (pathname-device source))))
       (sxcl--path-translate-directory (pathname-directory source) (pathname-directory from)
                             (pathname-directory to) flip)
       (field 'pathname-name)
       (field 'pathname-type)
       (let ((version (pathname-version to)))
         (cond ((and (null version) (null (pathname-host source))) nil)
               ((member version '(nil :wild)) (pathname-version source))
               (t version)))))))

(defun logical-pathname-translations (host)
  (cdr (sxcl--logical-host-entry host)))

(defun (setf logical-pathname-translations) (translations host)
  (unless (and (stringp host) (plusp (length host))
               (every (lambda (c) (or (alphanumericp c) (char= c #\-))) host))
    (error "Invalid logical pathname host ~S" host))
  ;; The new host must be visible when parsing both sides of a rule.
  ;; Publish only after every rule has parsed successfully.
  (let* ((entry (list (string-upcase host)))
         (hosts (cons entry (remove (sxcl--logical-host-entry host) *sxcl-logical-hosts*))))
    (let ((*sxcl-logical-hosts* hosts))
      (setf (cdr entry)
            (mapcar (lambda (rule)
                      (destructuring-bind (from to) rule
                        (list (parse-namestring from host) (pathname to))))
                    translations)))
    (setq *sxcl-logical-hosts* hosts)
    translations))

(defun translate-logical-pathname (path &key)
  (let ((p (pathname path)) (seen nil))
    (loop while (pathname-host p) do
      (when (or (member (namestring p) seen :test #'string=) (>= (length seen) 128))
        (sxcl--file-fail p "Circular logical pathname translations"))
      (push (namestring p) seen)
      (let ((rule (find-if (lambda (rule) (pathname-match-p p (first rule)))
                           (logical-pathname-translations (pathname-host p)))))
        (unless rule (sxcl--file-fail p "No matching logical pathname translation"))
        (setq p (translate-pathname p (first rule) (second rule)))))
    p))
