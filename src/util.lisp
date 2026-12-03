;;;;
;;;; misc utilities, :used everywhere
;;;;
(uiop/package:define-package #:weave-utils
  (:use :cl #:alexandria-2)
  (:export #:disp
           #:addr-str
           #:list-insert
           #:list-update
           #:list-remove
           #:tree-ref
           #:tree-update
           #:with-lookup
           #:or-f
           #:and-f
           #:+fail+
           #:string-drop
           #:split-string
           #:flex-vector
           #:external-symbol-p
           #:defrecord
           #:shallow-copy-record
           #:with-timing
           #:strcat
           #:vconc
           #:lambda-list-section-start
           #:short-package-name
           #:lerp-from-black
           #:reresolve-package))

(in-package #:weave-utils)

(defmacro disp (form &optional (stream t))
  (once-only ((res form))
    `(progn
       (format ,stream "~%~s~%|> ~s~%" ',form ,res)
       ,res)))

(defun addr-str (obj &optional (len 3))
  (let* ((str (delete-if (lambda (c)
                           (member c '(#\# #\< #\> #\Space #\{ #\})))
                         (with-output-to-string (s)
                           (print-unreadable-object (obj s :identity t)))))
         (length (length str)))
    (if (>= length len) (subseq str (- length len)) str)))

(defun list-insert (list item i)
  "Functional insertion, may share structure"
  `(,@(subseq list 0 i) ,item ,@(nthcdr i list)))

(defun list-update (list item i)
  "Functional replace, may share structure."
  `(,@(subseq list 0 i) ,item ,@(nthcdr (1+ i) list)))

(defun list-remove (list i)
  "Functional deletion, may share structure."
  `(,@(subseq list 0 i) ,@(nthcdr (1+ i) list)))

(defun array-copy (array)
  (let ((copy (make-array (array-dimensions array)
               :element-type (array-element-type array))))
    (dotimes (i (array-total-size array) copy)
      (setf (row-major-aref copy i) (row-major-aref array i)))))

(defun tree-ref (tree path)
  "Reads the position at `path' (a list of integer indices) within `tree' - an arbitrary
cons/array structure such as quoted data. An empty `path' returns `tree' itself."
  (if (null path)
      tree
      (etypecase tree
        (cons (tree-ref (nth (car path) tree) (cdr path)))
        (array
         (let ((rank (array-rank tree)))
           (tree-ref (apply #'aref tree (subseq path 0 rank)) (nthcdr rank path)))))))

(defun tree-update (tree path new-value)
  "Functional replace, may share structure."
  (if (null path)
      new-value
      (etypecase tree
        (cons
         (list-update tree
          (tree-update (nth (car path) tree) (cdr path) new-value) (car path)))
        (array
         (let* ((rank (array-rank tree))
                (indices (subseq path 0 rank))
                (copy (array-copy tree)))
           (apply #'(setf aref)
                  (tree-update (apply #'aref tree indices) (nthcdr rank path) new-value)
                  copy indices)
           copy)))))

(defmacro with-lookup ((name (&rest mvcall) &optional otherwise) &body then)
  (with-gensyms (blockname present-p)
    `(block ,blockname
       (multiple-value-bind (,name ,present-p)
           ,mvcall
         (when ,present-p
           (return-from ,blockname
            (progn
              ,@then))))
       ;; don't leak name to the else branch
       ,otherwise)))

(define-modify-macro or-f (&rest forms) or)

(define-modify-macro and-f (&rest forms) and)

(define-constant +fail+ (list t) :test 'equal)

(defun string-drop (string n)
  (subseq string 0 (- (length string) n)))

(defun split-string (text c)
  (loop for start = 0 then (1+ end)
        for end = (position c text :start start)
        collect (subseq text start end)
        while end))

(defun flex-vector ()
  (make-array 0 :fill-pointer t :adjustable t))

(defun external-symbol-p (sym package)
  (eq :external (nth-value 1 (find-symbol sym package))))

(defmacro defrecord (name superclasses slots &rest options)
  "Define `name' with `superclasses' and `slots', using classes unless :REPRESENTATION
is :STRUCT. Slots are immutable, generating readers. :MUTABLE T makes an accessor
(prefixed if :STRUCT). Omitting :INIT requires a value at construction."
  (let ((representation :class)
        (seen-representation nil)
        (documentation nil)
        (seen-documentation nil))
    (dolist (option options)
      (trivia:match option
        ((list :representation (or :class :struct))
         (when seen-representation
           (error "Duplicate :REPRESENTATION"))
         (setf seen-representation t representation (second option)))
        ((list :documentation (type string))
         (when seen-documentation
           (error "Duplicate :DOCUMENTATION"))
         (setf seen-documentation t documentation (second option)))
        (t (error "Invalid option spec: ~S" option))))
    (labels ((parse-slot (spec)
               (let* ((slot-name (car spec))
                      (mutable nil)
                      (mutablep nil)
                      (initform nil)
                      (initformp nil)
                      (slot-type t)
                      (seen-type nil))
                 (unless (symbolp slot-name)
                   (error "Invalid slot name in ~S." spec))
                 (doplist (option value (cdr spec))
                   (case option
                     (:init
                      (when initformp
                        (error "Duplicate :INIT in slot ~S." slot-name))
                      (setf initformp t initform value))
                     (:mutable
                      (when mutablep
                        (error "Duplicate :MUTABLE in slot ~S." slot-name))
                      (unless (typep value 'boolean)
                        (error ":MUTABLE must be a boolean: ~S." value))
                      (setf mutablep t mutable value))
                     (:type
                      (when seen-type
                        (error "Duplicate :TYPE in slot ~S." slot-name))
                      (setf seen-type t slot-type value))
                     (otherwise (error "Bad slot spec ~S" spec))))
                 (unless initformp
                   (setf initform `(error "~A not provided" ,(symbol-name slot-name))))
                 (list slot-name initform slot-type mutable))))
      (let ((parsed-slots (mapcar #'parse-slot slots)))
        (ecase representation
          (:class
           `(progn
              (defclass ,name ,superclasses
                ,(loop for (slot-name initform slot-type mutable) in parsed-slots
                       collect `(,slot-name :initarg ,(make-keyword slot-name) :initform
                                 ,initform :type ,slot-type
                                 ,@(if mutable
                                       `(:accessor ,slot-name)
                                       `(:reader ,slot-name))))
                ,@(when seen-documentation
                    `((:documentation ,documentation))))

              ;; constructor
              ,@`((defun ,(symbolicate "MAKE-" name) (&rest initargs)
                    (apply #'make-instance ',name initargs)))
              (setf (get ',(symbolicate "MAKE-" name) 'record-constructor) ',name)
              ;; type predicate
              (defun ,(symbolicate name "-P") (x)
                (typep x ',name))

              ',name))
          (:struct
           (when (> (length superclasses) 1)
             (error "Structures support single inheritance only."))
           `(progn
              (defstruct (,name (:copier nil)
                          ,@(when superclasses
                              `((:include ,(first superclasses)))))
                ,@(when seen-documentation
                    `(,documentation))
                ,@(loop for (slot-name initform slot-type mutable) in parsed-slots
                        collect `(,slot-name ,initform :type ,slot-type :read-only
                                  ,(not mutable))))

              ',name)))))))

(defun shallow-copy-record (record)
  "Copies the bound slots of the class-backed `record', sharing their values."
  (let ((copy (allocate-instance (class-of record))))
    (dolist (slot (sb-mop:class-slots (class-of record)) copy)
      (let ((name (sb-mop:slot-definition-name slot)))
        (when (slot-boundp record name)
          (setf (slot-value copy name) (slot-value record name)))))))

(defmacro with-timing (printer &body body)
  (with-gensyms (begin)
    `(let ((,begin (get-internal-real-time)))
       ,@body
       (funcall ,printer (- (get-internal-real-time) ,begin)))))

(defun strcat (&rest designators)
  "Returns a fresh string formed by concatenating `designators'."
  (declare (optimize speed))
  (let* ((total-length (reduce #'+ designators
                               :key (lambda (d)
                                      (length (string d)))))
         (out (make-string total-length)))
    (loop with i = 0
          for d in designators
          for str = (string d)
          do (replace out str :start1 i)
             (incf i (length str)))
    out))

(defun vconc (a b)
  "Destructively appends simple-arrays."
  (declare (optimize speed) (type simple-array a b))
  (let* ((alen (length a))
         (out (adjust-array a (+ (length a) (length b)))))
    (replace out b :start1 alen)
    out))

(defun lambda-list-section-start (arglist keywords)
  "Counts positional parameters before a member of `keywords' in `arglist'.
Returns the preceding parameters as a second value."
  (when (proper-list-p arglist)
    (loop with count = 0
          with parameters = nil
          for tail on arglist
          for parameter = (car tail)
          do (when (member parameter keywords)
               (return (values count (nreverse parameters))))
             (case parameter
               ((&rest &body &whole &environment) (pop tail))
               (&aux (return nil))
               ((&optional &allow-other-keys))
               (otherwise
                (when (member parameter lambda-list-keywords)
                  (return nil))
                (push parameter parameters)
                (incf count)))
          finally (return (values nil (nreverse parameters))))))

(defun short-package-name (home)
  (if home
      (first (stable-sort (cons (package-name home) (copy-list (package-nicknames home)))
              #'<
              :key #'length))
      *package*))

(defun reassoc (alist key new &key (test #'eql))
  (if-let (pos (position key alist :key #'car :test test))
    ;; i < pos until loop end, i refers to list index
    (loop with prefix = ()
          for rest on alist
          for i from 0 below pos
          do (push (car rest) prefix)
          finally (return (revappend prefix (acons key new (cdr rest)))))
    (acons key new alist)))

(defun reresolve-package (new-name package)
  (multiple-value-bind (s status)
      (find-symbol new-name package)
    (if status (symbol-package s) package)))
