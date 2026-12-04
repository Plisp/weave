(in-package #:weave-tests)

(define-test editing)

;;; rendering

(define-test quasiquote-evaluated-editing :parent editing
  (let ((ui (ui-for "`(a ,(+ x 1) ,@(list y z))")))
    (goto ui '(parse:thing 1 1))
    (is eq 'parse:eval-form (w::locsort (w::focus ui)))
    (press ui :rubout)
    (is equal "(QUASIQUOTE (A (UNQUOTE _) (UNQUOTE-SPLICING (LIST Y Z))))"
        (code ui))
    (press ui #\3)
    (is equal "(QUASIQUOTE (A (UNQUOTE 3) (UNQUOTE-SPLICING (LIST Y Z))))"
        (code ui))
    (goto ui '(parse:thing 2 1))
    (is eq 'parse:eval-form (w::locsort (w::focus ui)))
    (press ui :rubout #\()
    (is equal "(QUASIQUOTE (A (UNQUOTE 3) (UNQUOTE-SPLICING ())))" (code ui)))
  (let ((ui (ui-for "``(a ,x ,,x)")))
    (goto ui '(parse:thing 1 1 1))
    (is eq 'parse:unevaluated (w::locsort (w::focus ui)))
    (goto ui '(parse:thing 1 2 1 1))
    (is eq 'parse:eval-form (w::locsort (w::focus ui)))
    (press ui :rubout #\7)
    (is equal "(QUASIQUOTE (QUASIQUOTE (A (UNQUOTE X) (UNQUOTE (UNQUOTE 7)))))"
        (code ui))))

(define-test quasiquote-reader-wrapper-editing :parent editing
  (flet ((check (source id keys code path)
           (let ((ui (goto (ui-for source) id)))
             (apply #'press ui keys)
             (is equal code (code ui))
             (is equal path (focus-path ui)))))
    (check "`(a ,x b)" '(parse:thing 1 1) '(:space)
           "(QUASIQUOTE (A (UNQUOTE X) _ B))" '((parse:thing 2)))
    (check "`(a ',x b)" '(parse:thing 1 1 1) '(:space)
           "(QUASIQUOTE (A (QUOTE (UNQUOTE X)) _ B))" '((parse:thing 2)))
    (check "``,x" '(parse:thing 1 1) '(:space)
           "(QUASIQUOTE (QUASIQUOTE (UNQUOTE X)))" '((parse:thing 1 1)))
    (check "`(a ,(f y) b)" '(parse:thing 1 0) '(:rubout)
           "(QUASIQUOTE (A (F Y) B))" '((parse:thing 1)))
    (check "`(a ',x b)" '(parse:thing 1 1 0) '(:rubout)
           "(QUASIQUOTE (A (QUOTE X) B))" '((parse:thing 1 1)))
    (check "`(a ,x b)" '(parse:thing 1 1) '(:rubout :rubout)
           "(QUASIQUOTE (A B))" '((parse:thing 0)))
    (check "`(a ',x b)" '(parse:thing 1 1 1) '(:rubout :rubout)
           "(QUASIQUOTE (A B))" '((parse:thing 0)))
    (check "`(,x)" '(parse:thing 0 1) '(:rubout :rubout)
           "(QUASIQUOTE ())" '(parse:thing))
    (check "``,x" '(parse:thing 1 1) '(:rubout :rubout)
           "(QUASIQUOTE _)" '(parse:thing))))

(define-test quasiquote-nested-focus-editing :parent editing
  (flet ((check (source path keys code focus)
           (let ((ui (apply #'goto (ui-for source) path)))
             (apply #'press ui keys)
             (is equal code (code ui))
             (is equal focus (focus-path ui)))))
    (check "`(a ,(list y) b)" '((parse:thing 1 1) parse:op) '(#\()
           "(QUASIQUOTE (A (UNQUOTE (LIST Y)) B))" '((parse:thing 1 1) parse:op))
    (check "`(a ,(f z) b)" '((parse:thing 1 1) (parse:body 0)) '(#\()
           "(QUASIQUOTE (A (UNQUOTE (F (_ Z))) B))" '((parse:thing 1 1) (parse:body 0) parse:op))
    (check "`(a ,(list y) b)" '((parse:thing 1 1)) '(#\()
           "(QUASIQUOTE (A (UNQUOTE (_ (LIST Y))) B))" '((parse:thing 1 1) parse:op))
    (check "`(a ,(foo c b))" '((parse:thing 1 1) (parse:body 0)) '(:space)
           "(QUASIQUOTE (A (UNQUOTE (FOO C _ B))))" '((parse:thing 1 1) (parse:body 1)))
    (check "`(a b)" '(parse:thing :open) '(#\()
           "(QUASIQUOTE ((A B) _))" '((parse:thing 1)))
    (check "`(a (b c))" '((parse:thing 1) :open) '(#\()
           "(QUASIQUOTE (A ((B C) _)))" '((parse:thing 1 1)))))

(define-test holes-in-declarations :parent editing
  (let ((ui (goto (ui-for "(let ((a 1)) (declare (special a)) a)") '(parse:decls 0))))
    (press ui :space)
    (is equal "(LET ((A 1)) (DECLARE (SPECIAL A)) _ A)" (code ui))
    (is equal '((parse:decls 1)) (focus-path ui))
    (is eq t (not (null (lines ui))))
    (press ui :rubout)
    (is equal "(LET ((A 1)) (DECLARE (SPECIAL A)) A)" (code ui)))
  (let ((ui (goto (ui-for "(flet ((f (x) (declare (ignore x)) 1)) (f 1))")
                  '(parse:funs 0 1) '(parse:decls 0))))
    (press ui :space)
    (is equal "(FLET ((F (X) (DECLARE (IGNORE X)) _ 1)) (F 1))" (code ui))
    (is eq t (not (null (lines ui))))))

(define-test optional-slot-editing :parent editing

  (let ((ui (goto (ui-for "(load-time-value (f x))") 'parse:form)))
    (press ui :space)
    (is equal "(LOAD-TIME-VALUE (F X) _)" (code ui))
    (is equal '(parse:read-only-p) (focus-path ui))
    (press ui #\t)
    (is equal "(LOAD-TIME-VALUE (F X) T)" (code ui))
    (press ui :rubout :rubout)
    (is equal "(LOAD-TIME-VALUE (F X))" (code ui))
    (is equal '(parse:form) (focus-path ui))
    (is eq nil (slot-boundp (first (w::ast ui)) 'parse:read-only-p))
    (press ui '(:ctrl #\u))
    (is equal "(LOAD-TIME-VALUE (F X) _)" (code ui)))
  (let ((ui (goto (ui-for "(load-time-value (f x) t)") 'parse:form)))
    (press ui :space)
    (is equal "(LOAD-TIME-VALUE (F X) T)" (code ui))
    (is equal '(parse:read-only-p) (focus-path ui))))

(define-test nested-macro-lambda-list-editing :parent editing
  (flet ((check (source path keys expected focus)
           (let ((ui (apply #'goto (ui-for source) path)))
             (parachute:finish (apply #'press ui keys) "~a in ~a" keys source)
             (is equal (code (ui-for expected)) (code ui) "~a in ~a" keys source)
             (is equal focus (focus-path ui) "~a in ~a" keys source))))
    (check "(defmacro mm ((a (b c))) a)" '(parse:macro-code (parse:lambda-list 0 1 1)) '(:space)
           "(defmacro mm ((a (b c _))) a)" '(parse:macro-code (parse:lambda-list 0 1 2)))
    (check "(defmacro mm ((a (b (c d)))) a)" '(parse:macro-code (parse:lambda-list 0 1 1 1))
           '(:space)
           "(defmacro mm ((a (b (c d _)))) a)" '(parse:macro-code (parse:lambda-list 0 1 1 2)))
    (check "(defmacro mm (&key ((:k (v w)))) v)" '(parse:macro-code (parse:lambda-list 1 0 1 1))
           '(:space)
           "(defmacro mm (&key ((:k (v w _)))) v)"
           '(parse:macro-code (parse:lambda-list 1 0 1 2)))
    (check "(defmacro mm ((a (b c))) a)" '(parse:macro-code (parse:lambda-list 0 1 1))
           '(:rubout :rubout)
           "(defmacro mm ((a (b))) a)" '(parse:macro-code (parse:lambda-list 0 1 0)))
    (check "(defmacro mm ((a (b (c d)))) a)" '(parse:macro-code (parse:lambda-list 0 1 1 1))
           '(:rubout :rubout)
           "(defmacro mm ((a (b (c)))) a)" '(parse:macro-code (parse:lambda-list 0 1 1 0)))
    ;; a nested destructuring list is a lambda list with its own keyword sections
    (check "(defmacro m ((a &optional (b 1))) a)" '(parse:macro-code (parse:lambda-list 0 2 1))
           '(:space)
           "(defmacro m ((a &optional (b 1 _))) a)" '(parse:macro-code (parse:lambda-list 0 2 2)))
    (check "(defmacro m ((a &optional (b 1 s))) a)" '(parse:macro-code (parse:lambda-list 0 2 1))
           '(:rubout :rubout)
           "(defmacro m ((a &optional (b _ s))) a)" '(parse:macro-code (parse:lambda-list 0 2 1)))
    (check "(defmacro m ((a &optional (b 1 s))) a)" '(parse:macro-code (parse:lambda-list 0 2 2))
           '(:space)
           "(defmacro m ((a &optional (b 1 s) _)) a)" '(parse:macro-code (parse:lambda-list 0 3)))
    (check "(defmacro m ((a &key ((:k v) 1))) a)" '(parse:macro-code (parse:lambda-list 0 2 0 0))
           '(#\()
           "(defmacro m ((a &key ((:k v) 1))) a)" '(parse:macro-code (parse:lambda-list 0 2 0 0)))))

(define-test positional-list-editing :parent editing
  (flet ((check (source path keys code focus)
           (let ((ui (apply #'goto (ui-for source) path)))
             (apply #'press ui keys)
             (is equal code (code ui))
             (is equal focus (focus-path ui)))))
    (check "(let ((a 1)) a)" '((parse:vars 0 0)) '(:space)
           "(LET ((A 1)) A)" '((parse:vars 0 1)))
    (check "(let ((a)) a)" '((parse:vars 0 0)) '(:space)
           "(LET ((A _)) A)" '((parse:vars 0 1)))
    (check "(let ((a 1)) a)" '((parse:vars 0 1)) '(:space)
           "(LET ((A 1) (_ _)) A)" '((parse:vars 1 0)))
    (check "(flet ((f (x) x)) (f 1))" '((parse:funs 0 0)) '(:space)
           "(FLET ((F (X) X)) (F 1))" '((parse:funs 0 1)))
    (check "(flet ((f (x) x)) (f 1))" '((parse:funs 0 1)) '(:space)
           "(FLET ((F (X) X) (_ () _)) (F 1))" '((parse:funs 1 0)))
    (check "(macrolet ((m (a) a)) (m 1))" '((parse:macro-defs 0 0)) '(:space)
           "(MACROLET ((M (A) A)) (M 1))" '((parse:macro-defs 0 1)))
    (check "(symbol-macrolet ((s (car y))) s)" '((parse:macro-code 0 1)) '(:space)
           "(SYMBOL-MACROLET ((S (CAR Y)) (_ _)) S)" '((parse:macro-code 1 0)))
    (check "(lambda (x &optional (y 1)) y)" '(parse:fun-code (parse:lambda-list 2 0)) '(:space)
           "(LAMBDA (X &OPTIONAL (Y 1)) Y)" '(parse:fun-code (parse:lambda-list 2 1)))
    (check "(lambda (x &optional (y 1)) y)" '(parse:fun-code (parse:lambda-list 2 1)) '(:space)
           "(LAMBDA (X &OPTIONAL (Y 1 _)) Y)" '(parse:fun-code (parse:lambda-list 2 2)))
    (check "(lambda (x &optional (y 1 s)) y)" '(parse:fun-code (parse:lambda-list 2 2)) '(:space)
           "(LAMBDA (X &OPTIONAL (Y 1 S) _) Y)" '(parse:fun-code (parse:lambda-list 3)))
    (check "(lambda (x &optional (y 1 s)) y)" '(parse:fun-code (parse:lambda-list 2 1))
           '(:rubout :rubout)
           "(LAMBDA (X &OPTIONAL (Y _ S)) Y)" '(parse:fun-code (parse:lambda-list 2 1)))
    (check "(lambda (x &optional (y 1 s)) y)" '(parse:fun-code (parse:lambda-list 2 2))
           '(:rubout :rubout)
           "(LAMBDA (X &OPTIONAL (Y 1)) Y)" '(parse:fun-code (parse:lambda-list 2 1)))
    (check "(lambda (&key ((:k v) 1)) v)" '(parse:fun-code (parse:lambda-list 1 0 0)) '(:space)
           "(LAMBDA (&KEY ((K V) 1)) V)" '(parse:fun-code (parse:lambda-list 1 0 1)))
    (check "(lambda (&key ((:k v) 1)) v)" '(parse:fun-code (parse:lambda-list 1 0 1)) '(:space)
           "(LAMBDA (&KEY ((K V) 1)) V)" '(parse:fun-code (parse:lambda-list 1 1)))
    (check "(lambda (&aux (z 1)) z)" '(parse:fun-code (parse:lambda-list 1 1)) '(:space)
           "(LAMBDA (&AUX (Z 1 _)) Z)" '(parse:fun-code (parse:lambda-list 1 2)))
    (check "(lambda (&aux (z 1 s)) z)" '(parse:fun-code (parse:lambda-list 1 2)) '(:space)
           "(LAMBDA (&AUX (Z 1 S) _) Z)" '(parse:fun-code (parse:lambda-list 2)))
    (check "(defmethod m ((x integer)) x)" '(parse:fun-code (parse:lambda-list 0 1)) '(:space)
           "(DEFMETHOD M ((X INTEGER) _) X)" '(parse:fun-code (parse:lambda-list 1)))
    (check "(defmacro mm ((a b)) a)" '(parse:macro-code (parse:lambda-list 0 1)) '(:space)
           "(DEFMACRO MM ((A B _)) A)" '(parse:macro-code (parse:lambda-list 0 2)))))

(define-test bare-binding-editing :parent editing
  (flet ((check (source path keys code focus)
           (let ((ui (apply #'goto (ui-for source) path)))
             (apply #'press ui keys)
             (is equal code (code ui))
             (is equal focus (focus-path ui)))))
    (check "(let (a (b)) a)" '((parse:vars 0)) '(#\x)
           "(LET (AX (B)) AX)" '((parse:vars 0)))
    (check "(let (a (b)) a)" '((parse:vars 0)) '(:rubout)
           "(LET (_ (B)) A)" '((parse:vars 0)))
    (check "(let (a (b)) a)" '((parse:vars 0)) '(:rubout :rubout)
           "(LET ((B)) A)" '((parse:vars 0)))
    (check "(let* (a b) a)" '((parse:vars 1)) '(:rubout #\c)
           "(LET* (A C) A)" '((parse:vars 1)))
    (check "(let (a) a)" '((parse:vars 0)) '(:space)
           "(LET (A (_ _)) A)" '((parse:vars 1 0))))
  (let ((form (first (w::ast (ui-for "(let (a (b 1)) a)")))))
    (is eq 'parse:binder (parse:location-sort form '(parse:vars 0)))
    (is eq nil (parse:location-sort form '(parse:vars 1)))))

(define-test lambda-list-wrapping :parent editing
  (flet ((check (source path code)
           (let ((ui (apply #'goto (ui-for source) path)))
             (press ui #\()
             (is equal code (code ui)))))
    (check "(lambda (&optional (y 1)) y)" '(parse:fun-code (parse:lambda-list 1))
           "(LAMBDA (&OPTIONAL (Y 1)) Y)")
    (check "(lambda (&optional (y 1)) y)" '(parse:fun-code (parse:lambda-list 1 0))
           "(LAMBDA (&OPTIONAL ((Y _) 1)) Y)")
    (check "(lambda (&rest r) r)" '(parse:fun-code (parse:lambda-list 1))
           "(LAMBDA (&REST R) R)")
    (check "(lambda (&optional (y 1)) y)" '(parse:fun-code (parse:lambda-list 1 1))
           "(LAMBDA (&OPTIONAL (Y (_ 1))) Y)")
    (check "(lambda (&key (w 1)) w)" '(parse:fun-code (parse:lambda-list 1 0))
           "(LAMBDA (&KEY ((W _) 1)) W)")
    (check "(lambda (&key ((:k v) 1)) v)" '(parse:fun-code (parse:lambda-list 1 0 1))
           "(LAMBDA (&KEY ((K V) 1)) V)")
    (check "(defmacro m (&key ((:k v) 1)) v)" '(parse:macro-code (parse:lambda-list 1 0 1))
           "(DEFMACRO M (&KEY ((K V) 1)) V)")
    (check "(defmacro m (a &optional (b 1)) a)" '(parse:macro-code (parse:lambda-list 2 0))
           "(DEFMACRO M (A &OPTIONAL (B 1)) A)")
    (check "(defmacro m (a &optional (b 1)) a)" '(parse:macro-code (parse:lambda-list 2))
           "(DEFMACRO M (A &OPTIONAL (B 1)) A)")
    (check "(defmacro m (&key ((:k v) 1)) v)" '(parse:macro-code (parse:lambda-list 1))
           "(DEFMACRO M (&KEY ((K V) 1)) V)")
    (check "(defmacro m (a &optional b) a)" '(parse:macro-code (parse:lambda-list 1))
           "(DEFMACRO M (A &OPTIONAL B) A)")
    (check "(defmacro m (x &body body) x)" '(parse:macro-code (parse:lambda-list 1))
           "(DEFMACRO M (X &BODY BODY) X)")
    (check "(defmacro m ((a &optional b)) a)" '(parse:macro-code (parse:lambda-list 0 1))
           "(DEFMACRO M ((A &OPTIONAL B)) A)")
    (check "(defmacro m (x &body body) x)" '(parse:macro-code (parse:lambda-list 2))
           "(DEFMACRO M (X &BODY (BODY _)) X)")
    (check "(defmacro m ((a &optional b)) a)" '(parse:macro-code (parse:lambda-list 0 2))
           "(DEFMACRO M ((A &OPTIONAL (B _))) A)")
    (check "(defmethod m ((x integer) y) x)" '(parse:fun-code (parse:lambda-list 1))
           "(DEFMETHOD M ((X INTEGER) (Y _)) X)")
    (check "(defmethod m ((x integer) y) x)" '(parse:fun-code (parse:lambda-list 0 1))
           "(DEFMETHOD M ((X (INTEGER _)) Y) X)")
    (check "(defmethod m ((x integer) y) x)" '(parse:fun-code (parse:lambda-list 0 0))
           "(DEFMETHOD M ((X INTEGER) Y) X)")
    (check "(flet ((f (&optional (y 1 s)) y)) (f))" '((parse:funs 0 1) (parse:lambda-list 1 1))
           "(FLET ((F (&OPTIONAL (Y (_ 1) S)) Y)) (F))"))
  (let ((ui (goto (ui-for "(lambda (n x) n)") 'parse:fun-code '(parse:lambda-list 1))))
    (press ui :rubout #\& #\k #\e #\y)
    (is eq 'parse:unevaluated (w::locsort (w::focus ui)))
    (press ui :rubout)
    (is eq 'parse:binder (w::locsort (w::focus ui)))
    (press ui #\y :space #\b #\()
    (is equal "(LAMBDA (N &KEY (B _)) N)" (code ui)))
  (let ((ui (goto (ui-for "(flet ((f (&optional (y (g) s)) y)) (f))")
                  '(parse:funs 0 1) '(parse:lambda-list 1 1))))
    (press ui :rubout)
    (is equal "(FLET ((F (&OPTIONAL (Y _ S)) Y)) (F))" (code ui))))

(define-test binders-render-italic :parent editing
  (flet ((italic-cells (source)
           (let ((buffer (render-buffer (ui-for source))))
             (loop for x below 20
                   for cell = (aref buffer 0 x)
                   when (tui-sys:italicp (tui::cell-style cell))
                     collect (tui::cell-string cell)))))
    (is equal '("a" "b") (italic-cells "(lambda (a &key b) a)"))
    (is equal '("x") (italic-cells "(let ((x 1)) x)"))))

(define-test function-documentation-renders :parent editing
  (let* ((ui (ui-for "(defun g (x) \"first
second\" (declare (type fixnum x)) (+ x 1))"))
         (code (parse:fun-code (first (w::ast ui)))))
    (is = 1 (length (parse:body code)))
    (is equal "\"first
second\"" (parse:str (parse::docstring code))))
  (let ((code (make-instance 'parse:function-code
                             :lambda-list-kind :lambda
                             :lambda-list (parse:ref-list)
                             :docstring "raw documentation"
                             :body nil)))
    (lines (ui-for code))))

(define-test function-code-edit-docstring :parent editing
  (let ((ui (goto (ui-for "(defun f () \"doc\" (print 1))")
                  'parse:fun-code 'parse::docstring)))
    (w::descend ui 3)
    (press ui :space)
    (is equal "(DEFUN F () \"doc \" (PRINT 1))" (code ui))
    (is equal '(parse:fun-code parse::docstring 4) (focus-path ui))))

(define-test entry-point-top-level-is-a-list :parent editing
  (is equal t (listp (w::demo-ast)))
  (let ((forms (w::parse-source "")))
    (is = 1 (length forms))
    (is equal 'parse:hole (type-of (first forms)))))

(define-test empty-source-renders-a-hole :parent editing
  (let ((ui (ui-for nil)))
    (is equal '("hole") (lines ui :rows 3 :cols 5))))

(define-test source-file-root-renders-vertically :parent editing
  (let ((ui (ui-for (list (parse "(f 1)") (parse "(g 2)")))))
    (flet ((rendered-line (row)
             (let ((buffer (render-buffer ui)))
               (string-right-trim
                " "
                (with-output-to-string (stream)
                  (dotimes (column (array-dimension buffer 1))
                    (write-string (tui::cell-string (aref buffer row column)) stream)))))))
      (is equal "f 1" (rendered-line 0))
      (is equal "" (rendered-line 1))
      (is equal "g 2" (rendered-line 2))
      (goto ui 1 '(parse:body 0))
      (press ui :rubout #\3)
      (is equal "g 3" (rendered-line 2)))))

(define-test top-level-window-follows-focus :parent editing
  (let* ((forms (loop for i below 8 collect (parse (format nil "(f ~d)" i))))
         (ui (ui-for forms)))
    (is equal '("f 0" "f 1") (lines ui :rows 3 :cols 20))
    (goto ui 5 '(parse:body 0))
    (is equal '("f 5" "f 6") (lines ui :rows 3 :cols 20))
    (is equal '(4 5 6 7)
        (mapcar #'w::segment-index
                (w::scroll-state-segments (w::scroll-state ui))))
    (within-time-limit (w::move-down (gethash (w::node-at (w::focus ui)) (w::node-views ui)) ui))
    (is equal '(6 parse:op) (focus-path ui))
    (is equal '("f 5" "f 6") (lines ui :rows 3 :cols 20))))

(define-test completion-clips-to-scrolled-viewport :parent editing
  (let* ((ui (ui-for (loop for i below 8 collect (parse (format nil "(f ~d)" i)))))
         (anchor (progn (goto ui 5 'parse:op) (focused ui))))
    (setf (w::completion-state ui)
          (make-instance 'w::completion-state :anchor anchor
                         :candidates '#(foo foobar foobaz)))
    (is equal '("f 5" "foo" "foobar") (lines ui :rows 3 :cols 20))
    (setf (w::completion-state ui) nil)
    (goto ui 5 '(parse:body 0))
    (w::swap-node (w::focus ui) (parse "9") ui)
    (is equal '("f 9" "f 6") (lines ui :rows 3 :cols 20))))

(define-test scrolling-down-keeps-focus-at-bottom :parent editing
  (let ((ui (ui-for (loop for i below 8 collect (parse (format nil "(f ~d)" i))))))
    (goto ui 1 'parse:op)
    (lines ui :rows 3 :cols 20)
    (loop for index from 2 to 4
          do (within-time-limit (w::move-down (gethash (focused ui) (w::node-views ui)) ui))
             (is equal (list (format nil "f ~d" (1- index))
                             (format nil "f ~d" index))
                 (lines ui :rows 3 :cols 20))
             (is = 2 (- (tui:rect-y (focus-rect ui))
                        (w::scroll-state-viewport (w::scroll-state ui)))))))

(define-test segment-focus-survives-redisplay :parent editing
  (let ((ui (ui-for (list (parse "(f 0)")
                          (parse (format nil "(defun g () ~s 1)"
                                         (format nil "first~%second")))
                          (parse "(f 2)")))))
    (goto ui 1 'parse:fun-code 'parse::docstring)
    (let ((first (lines ui :rows 3 :cols 20)))
      (is equal first (lines ui :rows 3 :cols 20))
      (parachute:true (assoc (focus-rect ui) (w::rect-highlights ui)))
      (is = 2 (tui:rect-rows (focus-rect ui))))))

(define-test rendering-clips-to-small-windows :parent editing
  (dolist (case '(("(f a b c)" 1 1)
                  ("(/ a b)" 1 3)
                  ("(* a (+ b c))" 1 4)))
    (destructuring-bind (source rows cols) case
      (is = (* rows cols)
          (array-total-size (render-buffer (ui-for source) :rows rows :cols cols))))))

(define-test file-loads-exact-owning-system :parent editing
  (let ((file (asdf:system-relative-pathname
               :alexandria "alexandria-1/strings.lisp")))
    (multiple-value-bind (forms system component end length)
        (w::parse-file-loading-system file)
      (is equal "alexandria" (asdf:component-name system))
      (is equal "strings" (asdf:component-name component))
      (is = length end)
      (is = 2 (length forms))
      (is equal (find-package :alexandria)
          (parse:home-package (first (parse:body (second forms))))))))

(define-test unexpanded-macro-name-is-highlighted :parent editing
  (let ((bad (cell-bgs (ui-for "(loop for i from 1 to 10 (print i))") 6))
        (good (cell-bgs (ui-for "(loop for i from 1 to 10 do (print i))") 6)))
    ;; only the four cells of the name differ, and they are orange
    (is equal (subseq good 4) (subseq bad 4))
    (is equal t (every (lambda (b) (/= b (first good))) (subseq bad 0 4)))
    (is equal t (apply #'= (subseq bad 0 4)))
    (is equal t (> (ldb (byte 8 16) (first bad)) (ldb (byte 8 0) (first bad)))))
  ;; a call that expands is not highlighted
  (is equal t (let ((bgs (cell-bgs (ui-for "(dolist (x xs) x)") 6)))
                (apply #'= bgs))))

(define-test macro-call-with-hole-op-renders :parent editing
  (let ((ui (ui-for (parse:update (parse "(when a)") '(parse:body 0) (parse:ref-list (parse:hole))))))
    (goto ui 'parse:op)
    (press ui :rubout :rubout :rubout :rubout)
    (is equal "(_ (_))" (code ui))))

;;; layout keys

(define-test let-bindings :parent editing
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) (f a) (g b))") 'parse:op)))
    (press ui :space)
    (is equal "(LET ((_ _) (A 1) (B 2)) (F A) (G B))" (code ui))
    (is equal '((parse:vars 0)) (focus-path ui)))
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) (f a))") '(parse:vars 0))))
    (press ui :space)
    (is equal "(LET ((A 1) (_ _) (B 2)) (F A))" (code ui))
    (is equal '((parse:vars 1 0)) (focus-path ui))
    (goto ui '(parse:vars 0))
    (press ui :space)
    (is equal '((parse:vars 1 0)) (focus-path ui))
    (is equal 1 (history-length ui)))
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) (f a))") '(parse:vars 1 0))))
    (press ui :rubout :rubout)
    (is equal "(LET ((A 1)) (F A))" (code ui))
    (is equal '((parse:vars 0)) (focus-path ui)))
  (let ((ui (goto (ui-for "(let ((a 1)) a)") '(parse:vars 0 0))))
    (press ui :rubout :rubout)
    (is equal "(LET ((_ _)) A)" (code ui)))
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) (f a))") 'parse:vars :open)))
    (press ui :space)
    (is equal "(LET ((_ _) (A 1) (B 2)) (F A))" (code ui))
    (is equal '((parse:vars 0 0)) (focus-path ui))))

(define-test body-forms :parent editing
  (let ((ui (goto (ui-for "(progn (f 1) (g 2))") '(parse::forms 0))))
    (press ui :rubout)
    (is equal "(PROGN (G 2))" (code ui)))
  (let ((ui (goto (ui-for "(progn (f 1) (g 2))") '(parse::forms 0))))
    (press ui :space)
    (is equal "(PROGN (F 1) _ (G 2))" (code ui))
    (is equal '((parse::forms 1)) (focus-path ui))))

(define-test emptying-a-slot-focuses-its-template :parent editing
  (flet ((empty (source &rest path)
           (let ((ui (apply #'goto (ui-for source) path)))
             (press ui :rubout :rubout)
             (list (code ui) (focus-path ui)))))
    (is equal '("(RETURN-FROM B)" (parse:name)) (empty "(return-from b 1)" 'parse:value))
    (is equal '("(BLOCK B _)" ((parse:body 0))) (empty "(block b 1)" '(parse:body 0)))
    (is equal '("(IF A _)" (parse:then)) (empty "(if a b)" 'parse:then))
    (is equal '("(PROGN _)" ((parse::forms 0))) (empty "(progn 1)" '(parse::forms 0)))
    (is equal '("(UNWIND-PROTECT A _)" ((parse::cleanup 0)))
        (empty "(unwind-protect a b)" '(parse::cleanup 0)))
    (is equal '("(LET* ((A)) 2)" ((parse:vars 0 0)))
        (empty "(let* ((a 1)) 2)" '(parse:vars 0 1)))
    (is equal '("(FLET ((_ () _)) 2)" ((parse::funs 0 0)))
        (empty "(flet ((f () 1)) 2)" '(parse::funs 0 1))))
  ;; one undo step per emptied slot
  (let ((ui (goto (ui-for "(block b 1)") '(parse:body 0))))
    (press ui :rubout :rubout)
    (is equal 2 (history-length ui))
    (press ui '(:ctrl #\u) '(:ctrl #\u))
    (is equal "(BLOCK B 1)" (code ui))))

(define-test quoted-trees :parent editing
  (let ((ui (goto (ui-for "'(a b)") '(parse::thing 0))))
    (press ui :space)
    (is equal "(QUOTE (A _ B))" (code ui))
    (is equal '((parse::thing 1)) (focus-path ui)))
  (let ((ui (goto (ui-for "'(a b)") 'parse::thing)))
    (press ui :rubout)
    (is equal "(QUOTE _)" (code ui)))
  (let ((ui (goto (ui-for "'(a b)") 'parse::thing :open)))
    (press ui :space)
    (is equal "(QUOTE (_ A B))" (code ui))
    (is equal '((parse::thing 0)) (focus-path ui)))
  (let ((ui (goto (ui-for "'(a b)") '(parse::thing 1))))
    (press ui #\()
    (is equal "(QUOTE (A (B _)))" (code ui))
    (is equal '((parse::thing 1 1)) (focus-path ui))))

(define-test lambda-lists :parent editing
  (let ((ui (goto (ui-for "(lambda (x y) x)") 'parse:fun-code '(parse:lambda-list 0))))
    (press ui :space)
    (is equal '(parse:fun-code (parse:lambda-list 1)) (focus-path ui))
    (goto ui 'parse:fun-code '(parse:lambda-list 0))
    (press ui :space)
    (is equal 1 (history-length ui)))
  (let ((ui (goto (ui-for "(lambda (x) x)") 'parse:fun-code '(parse:lambda-list 0))))
    (press ui #\()
    (is equal "(LAMBDA ((X _)) X)" (code ui))
    (is equal '(parse:fun-code (parse:lambda-list 0 1)) (focus-path ui))
    (press ui '(:ctrl #\u))
    (is equal "(LAMBDA (X) X)" (code ui))))

;;; macro calls

(define-test macro-space-jumps-to-holes :parent editing
  (let ((ui (goto (ui-for "(loop for x in xs)") '(parse:body 2))))
    (press ui :space)
    (is equal "(LOOP FOR X IN _ XS)" (code ui))
    (goto ui '(parse:body 2))
    (press ui :space)
    (is equal '((parse:body 3)) (focus-path ui))
    (is equal 1 (history-length ui))))

(define-test macro-list-edits-follow-reparse :parent editing
  (let ((ui (goto (ui-for "(loop for x in xs)") '(parse:body 3))))
    (press ui :rubout :rubout #\( :space #\x)
    (is equal "(LOOP FOR X IN (_ X))" (code ui))
    (goto ui '(parse:body 3 0))
    (press ui :rubout)
    (is equal "(LOOP FOR X IN (X))" (code ui))
    (is equal '((parse:body 3) parse:op) (focus-path ui)))
  (let ((ui (goto (ui-for "(loop for x in xs)") '(parse:body 3))))
    (press ui #\()
    (is equal "(LOOP FOR X IN (XS _))" (code ui))
    (is equal '((parse:body 3) (parse:body 0)) (focus-path ui))))

(define-test typing-a-call-into-a-macro-argument :parent editing
  (let ((ui (goto (ui-for "(loop for x in xs)") '(parse:body 3))))
    (press ui :rubout :rubout #\( #\q #\u #\o #\t #\e)

    (w::start-completion nil ui)
    (select-completion ui 'quote)
    (press ui #\Newline #\a)
    (is equal "(LOOP FOR X IN (QUOTE A))" (code ui))))

;;; enter

(define-test enter-makes-calls :parent editing
  (let ((ui (goto (ui-for "(print f)") '(parse:body 0))))
    (press ui :enter)
    (is equal "(PRINT (F))" (code ui))
    (is equal '((parse:body 0) parse:op) (focus-path ui)))
  (let ((ui (goto (ui-for "(list cons)") '(parse:body 0))))
    (press ui :enter)
    (is equal "(LIST (CONS _ _))" (code ui)))
  (let ((ui (goto (ui-for "(list when)") '(parse:body 0))))
    (press ui :enter)
    (is equal "(LIST (WHEN _))" (code ui))
    (is equal '((parse:body 0) (parse:body 0)) (focus-path ui)))
  (let ((ui (goto (ui-for "(let ((a 1)) a)") '(parse:vars 0 0))))
    (press ui :enter)
    (is equal "(LET ((A 1)) A)" (code ui))))

(define-test completion-then-enter :parent editing
  (flet ((complete (word)
           (let ((ui (goto (ui-for "(list xs)") '(parse:body 0))))
             (apply #'press ui :rubout :rubout (coerce word 'list))
             (w::start-completion nil ui)
             (select-completion ui word)
             (press ui #\Newline)
             ui)))
    (is equal "(LIST (CONS _ _))" (code (complete "CONS")))
    (let ((ui (complete "WHEN")))
      (is equal "(LIST (WHEN _))" (code ui))
      (is equal '((parse:body 0) (parse:body 0)) (focus-path ui)))
    (is equal "(LIST MOST-POSITIVE-FIXNUM)" (code (complete "MOST-POSITIVE-FIXNUM")))))

(define-test empty-lists :parent editing
  (let ((ui (goto (ui-for "(print xs)") '(parse:body 0))))
    (press ui :rubout :rubout #\()
    (is equal "(PRINT ())" (code ui))
    (press ui :rubout)
    (is equal "(PRINT _)" (code ui))))

;;; navigation

(define-test parent-skips-plain-bodies :parent editing
  (let ((ui (goto (ui-for "(defun g (a) (if a (f 1) (g 2)))")
                  'parse:fun-code '(parse:body 0) 'parse:then)))
    (press ui '(:alt #\p))
    (is equal '(parse:fun-code (parse:body 0)) (focus-path ui))
    (press ui '(:alt #\n))
    (is equal '(parse:fun-code (parse:body 0) parse:then) (focus-path ui)))
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) (f a))") '(parse:vars 1 0))))
    (press ui '(:alt #\p))
    (is equal '((parse:vars 1)) (focus-path ui))
    (press ui '(:alt #\p))
    (is equal '(parse:vars) (focus-path ui))))

(define-test move-back-follows-layout-order :parent editing
  (flet ((back (source id) (w::move-back (parse source) id)))
    (is equal 'parse:op (back "(f 1)" '(parse:body 0)))
    (is equal '(parse:body 0) (back "(f 1 2)" '(parse:body 1)))
    (is equal 'parse:op (back "(f)" 'parse:op))
    (is equal 'parse::tag (back "(catch tag 1)" '(parse:body 0)))
    (is equal 'parse:name (back "(return-from b 1)" 'parse:value))
    (is equal 'parse:vars (back "(let* ((a 1)) 2)" '(parse:body 0)))
    (is equal 'parse:op (back "(let* ((a 1)) 2)" '(parse:vars 0)))
    (is equal '(parse:vars 0 0) (back "(let* ((a 1)) 2)" '(parse:vars 0 1)))
    (is equal '(parse:vars 0) (back "(let* ((a 1)) 2)" '(parse:vars 0 0)))
    ;; empty slots are skipped, or enter the last element
    (is equal 'parse:op (back "(eval-when () 1)" '(parse:body 0)))
    (is equal '(parse::situations 0) (back "(eval-when (:execute) 1)" '(parse:body 0)))
    (is equal 'parse:name (back "(defmethod f ((x t)) 1)" 'parse:fun-code))
    (is equal '(parse::qualifiers 0) (back "(defmethod f :around ((x t)) 1)" 'parse:fun-code)))
  (flet ((code-back (source &rest path)
           (let ((ui (apply #'goto (ui-for source) path)))
             (press ui :rubout :rubout)
             (list (code ui) (focus-path ui)))))
    (is equal '("(F)" (parse:op)) (code-back "(f 1)" '(parse:body 0)))
    (is equal '("(DEFUN G (X) _)" (parse:fun-code (parse:body 0)))
        (code-back "(defun g (x) 1)" 'parse:fun-code '(parse:body 0)))
    (is equal '("(DEFUN G (X) \"doc\" _)" (parse:fun-code (parse:body 0)))
        (code-back "(defun g (x) \"doc\" 1)" 'parse:fun-code '(parse:body 0)))
    (is equal '("(DEFUN G (X) \"doc\" (DECLARE (TYPE FIXNUM X)) _)"
                (parse:fun-code (parse:body 0)))
        (code-back "(defun g (x) \"doc\" (declare (type fixnum x)) 1)"
                   'parse:fun-code '(parse:body 0)))))

(define-test emptying-an-optional-slot :parent editing
  (let ((ui (goto (ui-for "(return-from b 1)") 'parse:value)))
    (press ui :rubout)
    (is equal "(RETURN-FROM B _)" (code ui))
    (is equal '(parse:value) (focus-path ui))
    (press ui :rubout)
    (is equal "(RETURN-FROM B)" (code ui))
    (is equal '(parse:name) (focus-path ui))))

(define-test focusing-a-body-asserts :parent editing
  (fail (press (goto (ui-for "(block b 1)") 'parse:body) #\z) error)
  (fail (press (goto (ui-for "(f 1)") 'parse:body) #\z) error)
  ;; syntax lists are focusable
  (is equal "(LET ((A 1)) A)" (code (press (goto (ui-for "(let ((a 1)) a)") 'parse:vars) #\z)))
  (is equal "(QUOTE (A))" (code (press (goto (ui-for "'(a)") 'parse::thing) #\z))))

(define-test first-hole-focus :parent editing
  (flet ((first-hole (syntax)
           (let ((ui (ui-for (parse:parse-syntax syntax))))
             (w::focus-first-hole ui)
             (focus-path ui))))
    (is equal '((parse:body 0)) (first-hole (parse:ref-list (sym "LIST") (parse:hole))))
    (is equal '((parse:body 0)) (first-hole (parse:ref-list (sym "WHEN") (parse:hole))))
    (is equal '((parse:body 0 0))
              (first-hole (parse:ref-list (sym "DOLIST") (parse:ref-list (parse:hole) (parse:hole)))))
    (is equal '(parse:op) (first-hole (parse:ref-list (sym "WHEN") (parse:ref-list (sym "PRINT") (parse:hole)))))
    (is equal '((parse:vars 0 1))
              (first-hole (parse:ref-list (sym "LET") (parse:ref-list (parse:ref-list (sym "X") (parse:hole)))
                                          (parse:hole))))
    (is equal '(parse::thing) (first-hole (parse:ref-list (sym "QUOTE") (parse:hole))))
    (is equal nil (first-hole (parse:ref-list (sym "FUNCTION")
                                              (parse:ref-list (sym "LAMBDA") (parse:ref-list (parse:hole))
                                                              (parse:hole)))))))

;;; binders

(defun binder-and-bound (source &rest path)
  (let ((ui (apply #'goto (ui-for source) path))
        (w::*render-environments* (make-hash-table :test #'eq)))
    (w::precompute-form-environments (car (last (w::stack ui))))
    (let* ((node (focused ui))
           (binder (w::compute-focus-binder node (w::stack ui) ui)))
      (list (when binder (parse:name binder))
            (and (parse:lexical-symbol-ref node (w::focus ui))
                 (not (w::symbol-ref-boundp node (w::stack ui) ui)))))))

(defun resolution-at (source namespace &rest path)
  (let ((ui (apply #'goto (ui-for source) path))
        (w::*render-environments* (make-hash-table :test #'eq)))
    (w::precompute-form-environments (car (last (w::stack ui))))
    (multiple-value-bind (entry kind)
        (parse:env-lookup (focused ui) namespace (w::environment-at (w::stack ui)))
      (list (when entry (sx (alexandria:ensure-car entry))) kind))))

(define-test environment-transformers-special-scope :parent editing
  (is equal '(nil :special)
      (resolution-at "(let ((x 1)) (locally (declare (special x)) x))"
                     :variable '(parse:body 0) '(parse:body 0)))
  (is equal '("X" :lexical)
      (resolution-at "(locally (declare (special x)) (let ((x 1)) x))"
                     :variable '(parse:body 0) '(parse:body 0)))
  (is equal '("X" :lexical)
      (resolution-at "(let ((x 1)) (let ((y x)) (declare (special x)) y))"
                     :variable '(parse:body 0) '(parse:vars 0 1)))
  (is equal '(nil :special)
      (resolution-at "(let* ((x 1) (y x)) (declare (special x)) y)"
                     :variable '(parse:vars 1 1)))
  (is equal '(nil nil)
      (resolution-at "(let* ((y x) (x 1)) (declare (special x)) y)"
                     :variable '(parse:vars 0 1)))
  (is equal '(nil :special)
      (resolution-at "(lambda (x &optional (y x)) (declare (special x)) y)"
                     :variable 'parse:fun-code '(parse:lambda-list 2 1)))
  (is equal '(nil nil)
      (resolution-at "(lambda (&optional (y x)) (declare (special x)) y)"
                     :variable 'parse:fun-code '(parse:lambda-list 1 1)))
  (is equal '("X" :lexical)
      (resolution-at "(defmacro m ((x &optional (y x))) y)"
                     :variable 'parse:macro-code '(parse:lambda-list 0 2 1)))
  (dolist (source '("(flet ((f () nil)) (declare (special x)) x)"
                    "(labels ((f () nil)) (declare (special x)) x)"
                    "(macrolet ((m () nil)) (declare (special x)) x)"
                    "(symbol-macrolet ((m nil)) (declare (special x)) x)"))
    (is equal '(nil :special) (resolution-at source :variable '(parse:body 0)))))

(define-test environment-transformers-function-boundaries :parent editing
  (is equal '(nil nil)
      (resolution-at "(defun f () (f))" :function
                     'parse:fun-code '(parse:body 0) 'parse:op))
  (is equal '("F" :lexical)
      (resolution-at "(defun f (&optional (x (return-from f 1))) x)"
                     :block 'parse:fun-code '(parse:lambda-list 1 1) 'parse:name))
  (is equal '("F" :lexical)
      (resolution-at "(block f (defun f (&optional (x (return-from f 1))) x))"
                     :block '(parse:body 0) 'parse:fun-code '(parse:lambda-list 1 1) 'parse:name))
  (is equal '("F" :lexical)
      (resolution-at "(defun f () (return-from f 1))"
                     :block 'parse:fun-code '(parse:body 0) 'parse:name))
  (dolist (operator '(flet labels))
    (let ((source (format nil "(~a ((f (&optional (x (return-from f 1))) (return-from f x))) nil)"
                          operator)))
      (is equal '("F" :lexical)
          (resolution-at source :block '(parse:funs 0 1) '(parse:lambda-list 1 1) 'parse:name))
      (is equal '("F" :lexical)
          (resolution-at source :block '(parse:funs 0 1) '(parse:body 0) 'parse:name)))))

(defmacro environment-special-body (name form)
  `(locally (declare (special ,name)) ,form))

(define-test macro-environment-transformers-special-scope :parent editing
  (is equal '(nil :special)
      (resolution-at "(let ((x 1)) (weave-tests::environment-special-body x (print x)))"
                     :variable '(parse:body 0) '(parse:body 1) '(parse:body 0)))
  (is equal '(nil :special)
      (resolution-at "(destructuring-bind (x) '(1) (declare (special x)) (print x))"
                     :variable '(parse:body 3) '(parse:body 0)))
  (let* ((source "(weave-tests::environment-special-body x (print x))")
         (syntax (probe-driver-syntax source))
         (x (parse::gen-nth 1 syntax))
         (old-env (parse::env-with-specials (parse:make-env) (list x)))
         (call (parse::parse syntax old-env
                            (lambda (source ast) (declare (ignore source)) ast))))
    ;; A redundant declaration is still an effect when applied to a new parent.
    (is eq :special
        (nth-value 1 (parse:env-lookup x :variable
                                      (parse:location-env call '(parse:body 1)
                                                          (parse:make-env)))))
    (is eq nil (parse::%specials (parse:make-env))))
  (let* ((call (parse "(weave-tests::copied-body x (print x))"))
         (env (parse::env-with-specials (parse:make-env)
                                        (list (first (parse:body call)))))
         (inside (parse:location-env call '(parse:body 1) env)))
    ;; A new lexical binding overrides an incoming local special declaration.
    (is eq :lexical (nth-value 1 (parse:env-lookup (first (parse:body call)) :variable inside)))
    (is eq :special (nth-value 1 (parse:env-lookup (first (parse:body call)) :variable env)))))

(define-test environment-transformers-survive-copy-and-update :parent editing
  (let* ((original (parse "(defun f () (return-from f))"))
         (copy (parse:copy-node original)))
    (dolist (node (list original copy))
      (let* ((code (parse:fun-code node))
             (env (parse:location-env code '(parse:body 0)
                                      (parse:location-env node 'parse:fun-code (parse:make-env)))))
        (is eq (parse:name node) (parse:env-lookup (parse:name node) :block env))))
    (let* ((renamed (parse:update copy 'parse:name (sym "G" "WEAVE-TESTS")))
           (code (parse:fun-code renamed))
           (env (parse:location-env code '(parse:body 0)
                                    (parse:location-env renamed 'parse:fun-code (parse:make-env)))))
      (is eq (parse:name renamed) (parse:env-lookup (parse:name renamed) :block env))
      (is eq nil (parse:env-lookup (parse:name original) :block env)))))

(define-test binders-and-unbound-references :parent editing
  (is equal '("F" nil) (binder-and-bound "(flet ((f (x) x)) (f 1))" '(parse:body 0) 'parse:op))
  (is equal '("F" nil) (binder-and-bound "(flet ((f () 1)) (function f))" '(parse:body 0) 'parse:fun-designator))
  (is equal '(nil t) (binder-and-bound "(defun g (x) (h x))" 'parse:fun-code '(parse:body 0) 'parse:op))
  (is equal '("X" nil) (binder-and-bound "(defun g (x) (h x))" 'parse:fun-code '(parse:body 0) '(parse:body 0)))
  (is equal '(nil nil) (binder-and-bound "(print *standard-output*)" '(parse:body 0)))
  (is equal '(nil nil) (binder-and-bound "(open f :direction :output)" '(parse:body 1)))
  (is equal '(nil nil) (binder-and-bound "(list nil t)" '(parse:body 0)))
  (is equal '(nil t) (binder-and-bound "(list nosuchvar)" '(parse:body 0)))
  (is equal '("X" nil) (binder-and-bound "(loop for x in xs collect x)" '(parse:body 5)))
  (is equal '(nil t) (binder-and-bound "(loop for x in xs collect x)" '(parse:body 3)))
  (is equal '(nil nil) (binder-and-bound "(loop for x in xs collect x)" '(parse:body 0)))
  (is equal '("Y" nil) (binder-and-bound "(dolist (y ys) (print y))" '(parse:body 1) '(parse:body 0)))
  (is equal '("X" nil) (binder-and-bound "(loop for x in xs do (let ((x 2)) (print x)))"
                                         '(parse:body 5) '(parse:body 0) '(parse:body 0)))
  (is equal '("NEXT" nil) (binder-and-bound "(with-hash-table-iterator (next h) (next))"
                                            '(parse:body 1) 'parse:op))
  (is equal '(nil t) (binder-and-bound "(with-hash-table-iterator (next h) (nosuchfn))"
                                       '(parse:body 1) 'parse:op))
  (is equal '("OUTER" nil) (binder-and-bound "(loop named outer for x in xs do (return-from outer x))"
                                             '(parse:body 7) 'parse:name))
  (is equal '("B" nil) (binder-and-bound "(block b (return-from b 1))" '(parse:body 0) 'parse:name))
    (is equal '(nil t) (binder-and-bound "(block b (return-from nope 1))" '(parse:body 0) 'parse:name)))

;;; selections

(define-test selections-in-lists :parent editing
  (let ((ui (goto (ui-for "'(a b c d)") '(parse::thing 1))))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse::thing 0))
    (press ui '(:ctrl #\v))
    (is equal "(QUOTE (A B C B C D))" (code ui)))
  (let ((ui (goto (ui-for "'(a b)") '(parse::thing 0))))
    (press ui '(:shift :right) '(:ctrl #\x))
    (is equal "(QUOTE ())" (code ui))
    (is equal '(parse::thing) (focus-path ui)))
  (let ((ui (goto (ui-for "(let ((a 1) (b 2) (c 3)) a)") '(parse:vars 0))))
    (press ui '(:shift :right) '(:ctrl #\x))
    (is equal "(LET ((C 3)) A)" (code ui)))
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) a)") '(parse:vars 0))))
    (press ui '(:shift :right) '(:ctrl #\x))
    (is equal "(LET ((_ _)) A)" (code ui)))
  (let ((ui (goto (ui-for "(progn (f 1) (g 2))") '(parse::forms 0))))
    (press ui '(:shift :right) '(:ctrl #\x))
    (is equal "(PROGN _)" (code ui)))
  (let ((ui (goto (ui-for "(loop for (a b) in xs collect a)") '(parse:body 1 0))))
    (press ui '(:shift :right) '(:ctrl #\x))
    (is equal "(LOOP FOR () IN XS COLLECT A)" (code ui))))

(define-test paste-sorts :parent editing
  (let ((ui (goto (ui-for "(progn (f 1) (g 2) '(x))") '(parse::forms 0))))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse::forms 2) '(parse::thing 0))
    (press ui '(:ctrl #\v))
    (is equal "(PROGN (F 1) (G 2) (QUOTE (X (F 1) (G 2))))" (code ui)))
  (let ((ui (goto (ui-for "(progn (f 1) '(x))") '(parse::forms 0))))
    (press ui '(:ctrl #\c))
    (goto ui '(parse::forms 1) '(parse::thing 0))
    (press ui '(:ctrl #\v))
    (is equal "(PROGN (F 1) (QUOTE (X (F 1))))" (code ui)))
  (let ((ui (goto (ui-for "(progn '(a b c) (f 1))") '(parse::forms 0) '(parse::thing 1))))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse::forms 1))
    (press ui '(:ctrl #\v))
    (is equal "(PROGN (QUOTE (A B C)) (F 1))" (code ui))))

(define-test paste-checks-every-form :parent editing
  (let ((ui (goto (ui-for "(progn (loop for x in xs do (print x)) (f 1) '(z))")
                  '(parse::forms 0) '(parse:body 3))))
    (press ui '(:shift :right) '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse::forms 1))
    (press ui '(:ctrl #\v))
    (is equal "(PROGN (LOOP FOR X IN XS DO (PRINT X)) (F 1) (QUOTE (Z)))" (code ui))
    (goto ui '(parse::forms 2) '(parse::thing 0))
    (press ui '(:ctrl #\v))
    (is equal "(PROGN (LOOP FOR X IN XS DO (PRINT X)) (F 1) (QUOTE (Z XS DO (PRINT X))))"
        (code ui))))

(define-test paste-fills-holes :parent editing
  (let ((ui (goto (ui-for "(list a b)") '(parse:body 0))))
    (press ui '(:ctrl #\c))
    (goto ui '(parse:body 1))
    (press ui :rubout '(:ctrl #\v))
    (is equal "(LIST A A)" (code ui))
    (is equal '((parse:body 1)) (focus-path ui))))

(define-test paste-over-selections :parent editing
  (let ((ui (goto (ui-for "(let ((a 1) (b 2)) a)") '(parse:vars 0 0))))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse:vars 1 1))
    (press ui '(:shift :left) '(:ctrl #\v))
    (is equal "(LET ((A 1) (A 1)) A)" (code ui)))
  (let ((ui (goto (ui-for "(progn (let ((a 1)) a) (flet ((f (x) x)) (f 1)))")
                  '(parse::forms 0) '(parse:vars 0 0))))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse::forms 1) '(parse::funs 0 1))
    (press ui '(:shift :left) '(:ctrl #\v))
    (is equal "(PROGN (LET ((A 1)) A) (FLET ((F (X) X)) (F 1)))" (code ui)))
  (let ((ui (goto (ui-for "(progn (let ((a 1) (b 2)) a) (flet ((f (x) x)) (f 1)))")
                  '(parse::forms 0) '(parse:vars 0))))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse::forms 1) '(parse::funs 0))
    (press ui '(:ctrl #\v))
    (is equal "(PROGN (LET ((A 1) (B 2)) A) (FLET ((F (X) X)) (F 1)))" (code ui))))

(define-test paste-duplicates-after-selections :parent editing
  (let ((ui (goto (ui-for "'(a b c)") '(parse::thing 0))))
    (press ui '(:shift :right) '(:ctrl #\c) '(:ctrl #\v))
    (is equal "(QUOTE (A B A B C))" (code ui))))

(define-test paste-focuses-last-form :parent editing
  (let ((ui (goto (ui-for "'(a b c)") '(parse::thing 0))))
    (press ui '(:shift :right) '(:ctrl #\c) '(:ctrl #\v))
    (is equal '((parse::thing 3)) (focus-path ui))))

;;; goal stack and handles

(define-test move-parent-stops-at-toplevel :parent editing
  (let ((ui (ui-for "(f 1)")))
    (press ui '(:alt #\p) '(:alt #\p))
    (is equal nil (focus-path ui)))
  (let ((ui (goto (ui-for (list (parse "(f 1)") (parse "(g 2)"))) 1)))
    (press ui '(:alt #\p) '(:alt #\p))
    (is equal '(1) (focus-path ui)))
  (let ((ui (goto (ui-for "(f (g 1))") '(parse:body 0) '(parse:body 0))))
    (press ui '(:alt #\p) '(:alt #\p) '(:alt #\p) '(:alt #\p))
    (is equal nil (focus-path ui))
    (press ui '(:alt #\n) '(:alt #\n))
    (is equal '((parse:body 0) (parse:body 0)) (focus-path ui))))

(define-test move-to-outermost-form-stops-at-toplevel :parent editing
  (let ((ui (ui-for "(f 1)")))
    (press ui '(:alt #\P) '(:alt #\P))
    (is equal nil (focus-path ui)))
  (let ((ui (goto (ui-for (list (parse "(f 1)") (parse "(g 2)"))) 1)))
    (press ui '(:alt #\P) '(:alt #\P))
    (is equal '(1) (focus-path ui)))
  (let ((ui (goto (ui-for "(f (g 1))") '(parse:body 0) '(parse:body 0))))
    (press ui '(:alt #\P))
    (is equal nil (focus-path ui)))
  (let ((ui (goto (ui-for "(let ((x (g 1))) x)") '(parse:vars 0 1) '(parse:body 0))))
    (press ui '(:alt #\P))
    (is equal '((parse:vars 0 1)) (focus-path ui))))

(define-test move-child-without-goal-descends-to-first-child :parent editing
  (flet ((descended (source &rest path)
           (focus-path (press (apply #'goto (ui-for source) path) '(:alt #\n)))))
    (is equal '(parse:op) (descended "(f 1)"))
    (is equal '(parse:op) (descended "(let ((x 1)) x)"))
    (is equal '(parse:op) (descended "(when a (f 1))"))
    (is equal '((parse:body 0) parse:op) (descended "(f (g 1))" '(parse:body 0)))
    (is equal '((parse::thing 0)) (descended "'(a (b c))" 'parse::thing))
    (is equal '((parse::thing 1 0)) (descended "'(a (b c))" '(parse::thing 1)))
    (is equal '((parse:vars 0 0)) (descended "(let ((x 1)) x)" '(parse:vars 0)))
    (is equal '(parse:op) (descended "(f 1)" 'parse:op))
    (is equal '((parse:body 0)) (descended "(f 1)" '(parse:body 0))))
  (let ((ui (goto (ui-for "(f (g 1))") '(parse:body 0) '(parse:body 0))))
    (press ui '(:alt #\p) '(:alt #\p) '(:alt #\n) '(:alt #\n))
    (is equal '((parse:body 0) (parse:body 0)) (focus-path ui))))

(define-test goal-stack :parent editing
  (let ((ui (goto (ui-for "'(a (b c) d)") '(parse::thing 1 1))))
    (press ui '(:alt #\p) '(:alt #\p))
    (is equal '(parse::thing) (focus-path ui))
    (press ui '(:alt #\n) '(:alt #\n))
    (is equal '((parse::thing 1 1)) (focus-path ui))
    (press ui '(:alt #\n))
    (is equal '((parse::thing 1 1)) (focus-path ui)))
  (let ((ui (goto (ui-for "'(a (b c) d)") '(parse::thing 1 1))))
    (press ui '(:alt #\p) :space '(:alt #\n))
    (is equal '((parse::thing 2)) (focus-path ui))))

(define-test handle-cuts-its-list :parent editing
  (let ((ui (goto (ui-for "'(a (b c))") '(parse::thing 1) :open)))
    (press ui '(:ctrl #\x))
    (is equal "(QUOTE (A _))" (code ui))))

(define-test wrapping-holes :parent editing
  (let ((ui (goto (ui-for "'(a b)") '(parse::thing 1))))
    (press ui :space #\( #\( #\x)
    (is equal "(QUOTE (A B ((X))))" (code ui))
    (is equal '((parse::thing 2 0 0)) (focus-path ui)))
  (let ((ui (goto (ui-for "(loop for x in xs)") '(parse:body 3))))
    (press ui :space #\( #\( #\x)
    (is equal "(LOOP FOR X IN XS ((X)))" (code ui))))

;;; edited macro arguments

(define-test edited-macro-arguments-copy-and-paste :parent editing
  (let ((ui (goto (ui-for "(dolist (x xs) (print a) b)") '(parse:body 1) '(parse:body 0))))
    (press ui #\z)
    (goto ui '(parse:body 1))
    (press ui '(:ctrl #\c))
    (goto ui '(parse:body 2))
    (press ui '(:ctrl #\v))
    (is equal "(DOLIST (X XS) (PRINT AZ) B (PRINT AZ))" (code ui)))
  (let ((ui (goto (ui-for "(dolist (x xs) (print a) (print b))") '(parse:body 1) '(parse:body 0))))
    (press ui #\z)
    (goto ui '(parse:body 2) '(parse:body 0))
    (press ui #\y)
    (goto ui '(parse:body 1))
    (press ui '(:shift :right) '(:ctrl #\c))
    (goto ui '(parse:body 2))
    (press ui '(:ctrl #\v))
    (is equal "(DOLIST (X XS) (PRINT AZ) (PRINT BY) (PRINT AZ) (PRINT BY))" (code ui))))

(define-test macro-rubout-focus :parent editing
  (let ((ui (goto (ui-for "(when x)") '(parse:body 0))))
    (press ui :rubout :rubout)
    (is equal "(WHEN)" (code ui))
    (is equal '(parse:op) (focus-path ui)))
  (let ((ui (goto (ui-for "(loop for (a) in xs)") '(parse:body 1 0))))
    (press ui :rubout :rubout)
    (is equal "(LOOP FOR () IN XS)" (code ui))
    (is equal '((parse:body 1)) (focus-path ui))))

;;; function calls and undo

(define-test call-space :parent editing
  (let ((ui (goto (ui-for "(f a b)") '(parse:body 0))))
    (press ui :space)
    (is equal "(F A _ B)" (code ui))
    (press ui :space)
    (is equal "(F A _ _ B)" (code ui)))
  (let ((ui (goto (ui-for "(f a b)") '(parse:body 1))))
    (press ui :rubout)
    (goto ui '(parse:body 0))
    (press ui :space)
    (is equal '((parse:body 1)) (focus-path ui))
    (is equal 1 (history-length ui)))
  (let ((ui (goto (ui-for "(f a b)") 'parse:op)))
    (press ui :space)
    (is equal "(F _ A B)" (code ui))))

(define-test undo-and-redo :parent editing
  (let ((ui (goto (ui-for "(list a)") '(parse:body 0))))
    (press ui :space)
    (is equal "(LIST A _)" (code ui))
    (press ui '(:ctrl #\u))
    (is equal "(LIST A)" (code ui))
    (press ui '(:ctrl #\r))
    (is equal "(LIST A _)" (code ui))))

(define-test completing-a-macro-name-reparses-arguments :parent editing
  (let ((ui (goto (ui-for "(dolist (x xs) (print x))") 'parse:op)))
    (press ui :rubout :rubout #\s)
    ;; visible symbols also include names interned during intermediate macro edits
    (let ((state (w::completion-state ui)))
      (setf (w::completion-state ui)
            (w::copy-completion-state
             state :selection (position 'dolist (w::candidates state)))))
    (press ui #\Newline)
    (let ((form (first (w::ast ui))))
      (is equal 'parse:macro-call (type-of form))
      (is equal t (parse::expanded form))
      (is equal 'parse:ref-list (type-of (first (parse:body form)))))))

(define-test binders-through-expansion-lambdas :parent editing
  (is equal '("P" nil)
            (binder-and-bound "(multiple-value-bind (p q) (f) (print p))"
                              '(parse:body 2) '(parse:body 0))))

(define-test multiple-buffer-layout :parent editing
  (let* ((first (ui-for "alpha"))
         (ui (w::buffer-ui first))
         (second (w::add-buffer ui :package *package* :ast (list (parse "beta"))
                                    :source #p"example.lisp" :x 8 :y 2))
         (cells (render-buffer first :rows 6 :cols 20)))
    (is equal #p"example.lisp" (w::buffer-source second))

    (is eq first (w::focused-buffer ui))
    (is eq (w::ast second) (w::location-node (car (last (w::stack second)))))
    (is eq nil (eq (w::node-views first) (w::node-views second)))
    (is eq nil (eq (w::scroll-state first) (w::scroll-state second)))
    ;; Every buffer blends gold over its focused node, whichever buffer is active.
    (flet ((focus-blended-p (row col)
             (/= #xcb4b16 (tui-sys:bg (tui::cell-style (aref cells row col))))))
      (parachute:true (focus-blended-p 0 0))
      (parachute:true (focus-blended-p 2 8))
      (setf (w::focused-buffer ui) second)
      (setf cells (render-buffer first :rows 6 :cols 20))
      (parachute:true (focus-blended-p 0 0))
      (parachute:true (focus-blended-p 2 8)))
    ;; A buffer outside a resized terminal neither draws nor leaves a stale view.
    (render-buffer first :rows 1 :cols 4)
    (is eq nil (w::buffer-view second))))

(define-test multiple-buffer-input-and-history :parent editing
  (let* ((first (ui-for "a"))
         (ui (w::buffer-ui first))
         (second (w::add-buffer ui :package *package* :ast (list (parse "b")) :x 8 :y 2))
         (received nil))
    (render-buffer first :rows 6 :cols 20)
    (setf (slot-value ui 'tui::%screen) (w::make-cell-buffer 6 20))
    (flet ((send (event)
             (let ((*standard-output* (make-broadcast-stream))
                   (*terminal-io* (make-two-way-stream (make-string-input-stream "")
                                                      (make-broadcast-stream))))
               (tui:dispatch-event ui event))))
      ;; Mouse dispatch uses the topmost buffer and translates to local coordinates.
      (setf (tui:mouse-handler (w::buffer-view second))
            (lambda (view event)
              (declare (ignore view))
              (let ((data (tui:event-kind event)))
                (setf received (list (tui:mouse-data-row data)
                                     (tui:mouse-data-col data))))))
      (send (tui-sys:make-event :kind (tui-sys::make-mouse-data
                                     :button :left :state :click :row 3 :col 9)))
      (is eq second (w::focused-buffer ui))
      (is equal '(1 1) received)
      (send (event #\z))
      (is equal "A" (code first))
      (is equal "BZ" (code second))
      (is = 0 (history-length first))
      (is = 1 (history-length second))
      (send (tui-sys:make-event :kind (tui-sys::make-mouse-data
                                     :button :left :state :click :row 1 :col 1)))
      (send (event #\x))
      (is equal "AX" (code first))
      (is equal "BZ" (code second))
      (send (event '(:ctrl #\u)))
      (is equal "A" (code first))
      (is equal "BZ" (code second)))))

(define-test selection-and-clipboard-across-buffers :parent editing
  (let* ((first (goto (ui-for "(f a b)") '(parse:body 0)))
         (ui (w::buffer-ui first))
         (second (w::add-buffer ui :package *package* :ast (list (parse "(g c)")) :y 4)))
    (press first '(:shift :right) '(:ctrl #\c))
    (let ((selection (w::selection ui)))
      (is eq selection (w::selection first))
      (setf (w::focused-buffer ui) second)
      (is eq nil (eq selection (w::selection ui)))
      (is eq nil (w::selection second))
      (is eq t (w::selection-activep selection))
      (is eq nil (w::selection-activep (w::selection ui)))
      (goto second '(parse:body 0))
      (press second '(:ctrl #\v))
      (is equal "(G C A B)" (code second))
      (is equal "(F A B)" (code first)))))

(define-test enter-accepts-completion-selection :parent editing
  (let ((buffer (ui-for (parse:hole))))
    (press buffer #\c #\a #\r)
    (setf (w::completion-state buffer)
          (w::make-completion-state :anchor (focused buffer) :candidates #(cdr)))
    (press buffer :enter)
    (is equal "(CDR _)" (code buffer))))

(define-test completion-overlays-all-buffers :parent editing
  (let* ((buffer (ui-for "ca"))
         (ui (w::buffer-ui buffer))
         (other (w::add-buffer ui :package *package* :ast (list (parse "underneath")) :y 3)))
    (setf (w::buffer-x buffer) 3
          (w::buffer-y buffer) 2
          (w::completion-state buffer)
          (w::make-completion-state :anchor (focused buffer) :candidates #(car caar)))
    (let* ((cells (render-buffer buffer :rows 7 :cols 20))
           (overlay (first (tui:children (tui:root-view ui))))
           (rect (tui:rect overlay)))
      (is = 3 (tui:rect-x rect))
      (is = 3 (tui:rect-y rect))
      (is equal "car " (format nil "~{~a~}"
                                (loop for x from 3 below 7 collect
                                      (tui::cell-string (aref cells 3 x)))))
      (is eq other (w::buffer-at-point ui 4 4))
      ;; An overlay click must not focus the buffer beneath it.
      (setf (slot-value ui 'tui::%screen) (w::make-cell-buffer 7 20))
      (let ((*standard-output* (make-broadcast-stream))
            (*terminal-io* (make-two-way-stream (make-string-input-stream "")
                                               (make-broadcast-stream))))
        (tui:dispatch-event ui (tui-sys:make-event
                               :kind (tui-sys::make-mouse-data
                                      :button :left :state :click :row 4 :col 4))))
      (is eq buffer (w::focused-buffer ui)))))

(define-test scrolled-highlight-screen-coordinates :parent editing
  (let* ((bounds (tui:make-rect :x 8 :y 2 :rows 6 :cols 12))
         (view (tui:make-rect :x 1 :y 1 :rows 4 :cols 3))
         (visible (w::staging-to-absolute-coordinates view 3 bounds)))
    (is = 9 (tui:rect-x visible))
    (is = 2 (tui:rect-y visible))
    (is = 2 (tui:rect-rows visible))
    (is = 0 (tui:rect-rows (w::staging-to-absolute-coordinates view 6 bounds)))))

(define-test setf-function-name-rendering-and-editing :parent editing
  (let ((buffer (ui-for "#'(setf aref)")))

    (goto buffer '(parse:fun-designator 1))
    (is eq 'parse:unevaluated (w::locsort (w::focus buffer)))
    (is equal "AREF" (parse:name (focused buffer)))
    (press buffer #\x)
    (is equal "(FUNCTION (SETF AREFX))" (code buffer))

    (press buffer '(:ctrl #\u))))

(define-test default-special-forms-have-all-slots :parent editing
  (maphash
   (lambda (type layout)
     (let ((node (w::default-node layout)))
       (dolist (slot (c2cl:class-slots (find-class type)))
         (is eq (not (member (c2cl:slot-definition-name slot)
                            (parse:form-optional-slots type)))
             (slot-boundp node (c2cl:slot-definition-name slot))))
       (is eq t (stringp (draw (ui-for node))))
       (is eq t (typep (parse:to-syntax node) 'parse:ref-list))))
   w::*layouts*))

(define-test complete-let-with-enter :parent editing
  (let ((buffer (ui-for nil)))
    (press buffer #\l #\e #\t)

    (press buffer :enter)
    (is eq 'parse:let-form (type-of (first (w::ast buffer))))
    (is equal "(LET ((_ _)) _)" (code buffer))))

(define-test buffer-package-symbol-display :parent editing
  (let ((home (make-package (string (gensym "DISPLAY-HOME-")) :use nil))
        (target (make-package (string (gensym "DISPLAY-TARGET-")) :use nil)))
    (unwind-protect
         (let* ((symbol (intern "VISIBLE" home))
                (node (sym "VISIBLE" home))
                (buffer (w::add-buffer (make-instance 'w::ui)
                                        :ast (list node) :package target)))
           (export symbol home)
           (sb-ext:add-package-local-nickname "LOCAL" home target)
           (let ((*package* home)))
           (import symbol target)

           (unintern symbol target)
           (shadow "VISIBLE" target)

           (unexport symbol home)

           (setf (w::buffer-package buffer) home)
           (let ((*package* target)))
           (is equal ":visible" (w::symbol-ref-text (sym "VISIBLE" :keyword) target))
           (is equal "#:visible" (w::symbol-ref-text (sym "VISIBLE" nil) target))
           (multiple-value-bind (forms end package)
               (w::parse-source
                (format nil "(in-package ~s) visible" (package-name home)))
             (declare (ignore forms end))
             (is eq home package)))
      (delete-package target)
      (delete-package home))))

(define-test scrolling-up-does-not-stall :parent editing
  (let ((buffer (ui-for (loop for i below 10 collect (parse (format nil "(f ~d)" i))))))
    (goto buffer 7 'parse:op)
    (render-buffer buffer :rows 6 :cols 40)
    (loop for index downfrom 6 to 0
          do (within-time-limit (w::move-up (gethash (focused buffer) (w::node-views buffer)) buffer))
             (is = index (w::location-id (alexandria:lastcar (w::stack buffer))))
             (render-buffer buffer :rows 6 :cols 40))))

(define-test scrolling-up-reveals-bottom-of-preceding-form :parent editing
  (let ((buffer (ui-for (list (parse "(f 0)")
                             (parse "(progn (f 1) (f 2) (f 3) (f 4))")
                             (parse "(f 5)")
                             (parse "(f 6)")))))
    (goto buffer 2 'parse:op)
    (render-buffer buffer :rows 3 :cols 40)
    (within-time-limit (w::move-up (gethash (focused buffer) (w::node-views buffer)) buffer))
    (render-buffer buffer :rows 3 :cols 40)
    (let* ((state (w::scroll-state buffer))
           (position (w::scroll-state-position state))
           (segment (find 1 (w::scroll-state-segments state) :key #'w::segment-index)))
      (is = 1 (w::location-id (alexandria:lastcar (w::stack buffer))))
      (is = 1 (w::scroll-position-index position))
      (is = (1- (w::segment-rows segment)) (w::scroll-position-row position))
      (is eq t (plusp (w::scroll-position-row position)))
      (is = 0 (w::segment-index (first (w::scroll-state-segments state)))))))

(define-test backward-jump-stages-only-the-new-window :parent editing
  (let ((buffer (ui-for
                 (append (list (parse "(f 0)")
                               (parse "(progn (f 1) (f 2) (f 3) (f 4) (f 5))"))
                         (loop for i from 6 below 16
                               collect (parse (format nil "(f ~d)" i)))))))
    (goto buffer 2 'parse:op)
    (render-buffer buffer :rows 3 :cols 40)
    (goto buffer 1 '(parse:forms 0) 'parse:op)
    (render-buffer buffer :rows 3 :cols 40)
    (let* ((state (w::scroll-state buffer))
           (position (w::scroll-state-position state)))
      (is = 1 (w::scroll-position-index position))
      (is = (tui:rect-y (focus-rect buffer)) (w::scroll-state-viewport state))
      (is equal '(0 1 2) (mapcar #'w::segment-index (w::scroll-state-segments state))))))

(define-test buffer-state-and-root-location :parent editing
  (let* ((buffer (ui-for "(f 1)"))
         (state (w::buffer-state buffer)))
    (flet ((check-root ()
             (let ((root-location (car (last (w::stack buffer)))))
               (is eq t (integerp (w::location-id root-location)))
               (is eq (nth (w::location-id root-location) (w::ast buffer))
                   (w::node-at root-location))
               (is eq (w::ast buffer) (w::location-node root-location)))))
      (check-root)
      (goto buffer '(parse:body 0))
      (press buffer #\2)
      (check-root)
      (press buffer '(:ctrl #\u))
      (check-root)
      (press buffer '(:ctrl #\r))
      (check-root)
      (let ((old (w::render-state buffer)))
        (render-buffer buffer)
        (is eq nil (eq old (w::render-state buffer)))
        (is eq state (w::buffer-state buffer))
        (is eq nil (eq (w::node-views old) (w::node-views buffer)))))))

(define-test zipper-updates-preserve-earlier-selections :parent editing
  (let ((buffer (goto (ui-for "(f (g a b) c)") '(parse:body 0) '(parse:body 0))))
    (w::begin-selection buffer)
    (let ((initial (w::selection buffer)))
      (w::expand-selection buffer)
      (let* ((zipper (w::selection buffer))
             (depth (w::zipper-depth zipper)))
        (w::take-selection buffer zipper)
        (w::expand-selection buffer)
        (is eq 'w::selection (type-of initial))
        (is = depth (w::zipper-depth zipper))
        (is eq zipper (w::zipper buffer))
        (is eq t (> (w::zipper-depth (w::selection buffer)) depth))
        (w::shrink-selection buffer)
        (is = depth (w::zipper-depth (w::selection buffer)))
        (w::extend-selection buffer 1)
        (is eq 'w::selection (type-of (w::selection buffer)))
        (is = 0 (w::selection-point zipper))
        (is = 1 (w::selection-point (w::selection buffer)))
        (w::end-selection-mode buffer)
        (is eq t (w::selection-activep zipper))
        (is eq nil (w::selection-activep (w::selection buffer)))))))

(define-test render-state-publishes-only-on-success :parent editing
  (let ((buffer (ui-for "(f 1)")))
    (render-buffer buffer)
    (let* ((old (w::render-state buffer))
           (old-view (w::buffer-view old))
           (count (hash-table-count (w::node-views old)))
           (draw (fdefinition 'w::draw-buffer)))
      (unwind-protect
           (progn
             (setf (fdefinition 'w::draw-buffer)
                   (lambda (working)
                     (funcall draw working)
                     (error "Abort render")))
             (fail (render-buffer buffer)))
        (setf (fdefinition 'w::draw-buffer) draw))
      (is eq old (w::render-state buffer))
      (is eq old-view (w::buffer-view old))
      (is = count (hash-table-count (w::node-views old)))
      (render-buffer buffer)
      (is eq nil (eq old (w::render-state buffer)))
      (is eq nil (eq (w::stage-cache old) (w::stage-cache buffer))))))

(define-test event-copy-isolates-editing-and-global-effects :parent editing
  (let* ((buffer (goto (ui-for "(f a b)") '(parse:body 0)))
         (ui (w::buffer-ui buffer))
         (old (w::buffer-state buffer)))
    (render-buffer buffer)
    (multiple-value-bind (copies effects) (w::handle-ui-event ui (event #\z))
      (is eq old (w::buffer-state buffer))
      (is equal "(F A B)" (code buffer))
      (is equal "(F AZ B)" (code (first copies)))
      (is eq nil (w::selection effects)))
    (multiple-value-bind (copies effects)
        (w::handle-ui-event ui (event '(:shift :right)))
      (declare (ignore copies))
      (is eq nil (w::selection ui))
      (is = 1 (w::selection-point (w::selection effects))))))

(define-test completion-state-immutable :parent editing
  (let* ((buffer (ui-for "ca"))
         (ui (w::buffer-ui buffer))
         (completion (w::make-completion-state :anchor (focused buffer)
                                               :candidates #(car caar))))
    (setf (w::completion-state buffer) completion)
    (render-buffer buffer)
    (let ((copies (w::handle-ui-event ui (event #\r))))
      (is eq completion (w::completion-state buffer))
      (is equal "CA" (parse:name (w::anchor completion)))
      (is equalp #(car caar) (w::candidates completion))
      (is eq t (alexandria:set-equal
                '(car caar)
                (coerce (w::candidates (w::completion-state (first copies))) 'list))))))

(define-test failed-event-discards-state-and-effects :parent editing
  (let* ((buffer (goto (ui-for "(f a b)") '(parse:body 0)))
         (ui (w::buffer-ui buffer))
         (old (w::buffer-state buffer))
         (event (event '(:alt #\!)))
         (handlers w::*global-key-handlers*))
    (render-buffer buffer)
    (multiple-value-bind (previous present) (gethash event handlers)
      (unwind-protect
           (progn
             (setf (gethash event handlers)
                   (lambda (view working)
                     (declare (ignore view))
                     (w::extend-selection working 1)
                     (setf (w::goal-col working) 99)
                     (error "Abort event")))
             (fail (w::handle-ui-event ui event)))
        (if present (setf (gethash event handlers) previous) (remhash event handlers))))
    (is eq old (w::buffer-state buffer))
    (is = 1 (w::goal-col buffer))
    (is eq nil (w::selection ui))))

(defclass redisplay-escape-ui (tui:tui)
  ((depth :initform 0 :accessor escape-depth)
   (trace :initform nil :accessor escape-trace)))

(defmethod tui:redisplay ((ui redisplay-escape-ui))
  (error "The escape test must not reach the primary method."))

(defmethod tui:redisplay :around ((ui redisplay-escape-ui))
  (if (zerop (escape-depth ui))
      (progn
        (incf (escape-depth ui))
        (push (tui:redisplay ui) (escape-trace ui))
        (push :outer-resumed (escape-trace ui)))
      (progn
        (push :inner (escape-trace ui))
        (throw 'tui:next-redisplay nil)
        (push :unreachable (escape-trace ui)))))

(define-test redisplay-escape-unwinds-subclass-methods :parent editing
  (let ((ui (make-instance 'redisplay-escape-ui)))
    (is eq nil (catch 'tui:next-redisplay (tui:redisplay ui)))
    (is equal '(:inner) (escape-trace ui))
    (is eq nil (catch 'tui:next-redisplay (tui:redisplay ui)))))

(define-test evaluation-creates-floating-buffer :parent editing
  (let* ((buffer (goto (ui-for "42")))
         (ui (w::buffer-ui buffer)))
    (render-buffer buffer :rows 8 :cols 30)
    (multiple-value-bind (copies effects) (w::handle-ui-event ui (event '(:alt #\e)))
      (declare (ignore copies))
      (is = 1 (length (w::buffers ui)))
      (is = 1 (length (w::new-buffers effects)))
      (is eq t (w::floating (first (w::new-buffers effects)))))
    (setf (slot-value ui 'tui::%screen) (w::make-cell-buffer 8 30))
    (let ((*standard-output* (make-broadcast-stream))
          (*terminal-io* (make-two-way-stream (make-string-input-stream "")
                                             (make-broadcast-stream))))
      (tui:dispatch-event ui (event '(:alt #\e))))
    (is = 2 (length (w::buffers ui)))
    (let* ((result (second (w::buffers ui)))
           (cells (render-buffer buffer :rows 8 :cols 30))
           (x (w::buffer-x result))
           (y (w::buffer-y result)))
      (is eq ui (w::buffer-ui result))
      (is equal "42" (code result))
      (is equal "┌" (tui::cell-string (aref cells y x)))
      (is = #x606060 (tui-sys:fg (tui::cell-style (aref cells y x))))
      (is eq result (w::buffer-at-point ui (1+ y) (1+ x)))
      (setf (w::focused-buffer ui) result)
      (setf cells (render-buffer buffer :rows 8 :cols 30))
      (is = #xb0b0b0 (tui-sys:fg (tui::cell-style (aref cells y x))))
      (render-buffer buffer :rows 1 :cols 1)
      (is eq nil (w::buffer-view result)))))

(define-test floating-buffers-fit-contents :parent editing
  (let* ((base (ui-for "underneath"))
         (ui (w::buffer-ui base))
         (popup (w::add-buffer ui :ast (list (parse "42")) :floating t
                                 :x 18 :y 7 :package *package*)))
    (let* ((cells (render-buffer base :rows 8 :cols 20))
           (rect (w::buffer-outer-rect popup)))
      (is = 4 (tui:rect-cols rect))
      (is = 3 (tui:rect-rows rect))
      (is = 16 (tui:rect-x rect))
      (is = 5 (tui:rect-y rect))
      (is equal "┌" (tui::cell-string (aref cells 5 16)))
      (is equal "4" (tui::cell-string (aref cells 6 17)))
      (is eq popup (w::buffer-at-point ui 6 17)))
    (render-buffer base :rows 3 :cols 3)
    (let ((rect (w::buffer-outer-rect popup)))
      (is <= (tui:rect-x2 rect) 3)
      (is <= (tui:rect-y2 rect) 3))
    (render-buffer base :rows 1 :cols 1)
    (is = 1 (tui:rect-cols (w::buffer-outer-rect popup)))
    (is = 1 (tui:rect-rows (w::buffer-outer-rect popup)))))

(define-test result-pane-screen-anchor :parent editing
  (let* ((buffer (goto (ui-for "42")))
         (ui (w::buffer-ui buffer)))
    (setf (w::buffer-x buffer) 4 (w::buffer-y buffer) 3 (w::floating buffer) t)
    (render-buffer buffer)
    (let ((anchor (w::node-screen-rect buffer (w::node-at (w::focus buffer)))))
      (multiple-value-bind (copies effects) (w::handle-ui-event ui (event '(:alt #\e)))
        (declare (ignore copies))
        (let ((result (first (w::new-buffers effects))))
          (is = (tui:rect-x2 anchor) (w::buffer-x result))
          (is = (tui:rect-y anchor) (w::buffer-y result)))))))

(define-test pane-drag-capture-and-release :parent editing
  (let* ((base (ui-for "base"))
         (ui (w::buffer-ui base))
         (pane (w::add-buffer ui :ast (list (parse "42")) :floating t :x 5 :y 3)))
    (render-buffer base :rows 12 :cols 30)
    (setf (slot-value ui 'tui::%screen) (w::make-cell-buffer 12 30))
    (flet ((send (state row col &optional alt)
             (let ((*standard-output* (make-broadcast-stream))
                   (*terminal-io* (make-two-way-stream (make-string-input-stream "")
                                                      (make-broadcast-stream))))
               (tui:dispatch-event
                ui (tui-sys:make-event
                    :altp alt :kind (tui-sys::make-mouse-data
                                    :button :left :state state :row row :col col))))))
      (send :click 4 6 t)
      (is eq pane (w::focused-buffer ui))
      (is eq (w::buffer-id pane) (w::pane-drag-buffer-id (w::pane-drag ui)))
      ;; Motion outside the original pane continues without requiring Alt again.
      (send :drag 7 12)
      (is = 11 (w::buffer-x pane))
      (is = 6 (w::buffer-y pane))
      (send :release 1 1)
      (is eq nil (w::pane-drag ui))
      (send :drag 8 13)
      (is = 11 (w::buffer-x pane))
      (is = 6 (w::buffer-y pane)))))

(define-test reader-syntax-renders-punctuation :parent editing
  (is equal '("'x") (lines (ui-for "'x")))
  (is equal '("quote x") (lines (ui-for "(quote x)")))
  (is equal '("#'car") (lines (ui-for "#'car")))
  (is equal '("function car") (lines (ui-for "(function car)")))
  (is equal '("`(a ,b ,@c)") (lines (ui-for "`(a ,b ,@c)"))))

(define-test reader-marker-spacing-only-at-head :parent editing
  (let* ((buffer (ui-for "a"))
         (loc (w::focus buffer))
         (marker (parse:symbol-reify 'quote t))
         (rect (tui:make-rect :x 0 :y 0 :rows 4 :cols 20)))
    (flet ((positions (elements)
             (let ((positions nil)
                   (tui::*put-buffer* (w::make-cell-buffer 4 20)))
               (w::render-elements
                elements '((0 . nil)) (constantly loc) nil buffer rect nil
                (lambda (node stack context rect &key)
                  (declare (ignore node stack context))
                  (push (tui:rect-x rect) positions)
                  (make-instance 'tui:view :rect (tui:copy-rect rect :rows 1 :cols 1))))
               (nreverse positions))))
      (is equal '(0 1 3) (positions (list marker 'a 'b)))
      (is equal '(0 2 4) (positions (list 'a marker 'b)))
      (dolist (type '(parse::label-ref parse::dot-marker))
        (let ((node (make-instance type :name (if (eq type 'parse::label-ref) "1" ".")
                                        :home-package nil)))
          (is equal '(0 2 4) (positions (list node 'a 'b))))))))

(define-test unary-reader-prefixes :parent editing
  (dolist (symbol '(cl:quote cl:function eclector.reader:quasiquote
                    eclector.reader:unquote eclector.reader:unquote-splicing
                    parse:read-eval))
    (is eq t (not (null (parse:unary-reader-marker-p (parse::wrap-marker symbol))))))
  (is eq nil (parse:unary-reader-marker-p (sym "QUOTE")))
  (is eq nil (parse:unary-reader-marker-p (parse::wrap-marker 'cl:progn))))

(define-test debugger-restarts-survive-event-redraw :parent editing
  (let* ((ui (make-instance 'w::ui))
         (condition (make-condition 'simple-error :format-control "Debugger test"))
         (state (w::make-debug-state :debug-conditions (list condition)))
         (buffer (w::make-buffer :buffer-ui ui :buffer-state state)))
    (setf (w::buffers ui) (list buffer)
          (w::focused-buffer ui) buffer)
    (is eq :recovered
        (restart-case
            (progn
              (setf (w::debug-restarts state) (list (compute-restarts condition)))
              (slynk-backend:call-with-debugging-environment
               (lambda ()
                 ;; A redraw during another event must not capture its restart.
                 (restart-case (render-buffer buffer :rows 24 :cols 80)
                   (transient () :report "Temporary event restart" :wrong))
                 ;; The temporary restart is now inactive; entry zero still works.
                 (w::handle-ui-event ui (event #\0)))))
          (recover () :report "Recover original error" :recovered)))))

(define-test close-buffer-effect-and-completion :parent editing
  (let* ((first (ui-for "a"))
         (ui (w::buffer-ui first))
         (second (w::add-buffer ui :ast (list (parse "b")) :package *package*)))
    (setf (w::completion-state second)
          (w::make-completion-state :anchor (focused second) :candidates #(beta)))
    (multiple-value-bind (copies effects) (w::handle-ui-event ui (event '(:ctrl #\w)))
      (is = 2 (length (w::buffers ui)))
      (is equal (list (w::buffer-id first)) (w::closed-buffers effects))
      (is eq second (w::focused-buffer effects))
      (is eq nil (w::completion-state (second copies))))
    (render-buffer first)
    (setf (slot-value ui 'tui::%screen) (w::make-cell-buffer 12 70))
    (let ((*standard-output* (make-broadcast-stream))
          (*terminal-io* (make-two-way-stream (make-string-input-stream "")
                                             (make-broadcast-stream))))
      (tui:dispatch-event ui (event '(:ctrl #\w)))
      (is equal (list second) (w::buffers ui))
      (is eq nil (w::completion-state second))
      (tui:dispatch-event ui (event '(:ctrl #\w)))
      (is = 1 (length (w::buffers ui)))
      (let ((scratch (w::focused-buffer ui)))
        (is eq scratch (first (w::buffers ui)))
        (is eq nil (w::buffer-source scratch))
        (is eq nil (w::completion-state scratch))
        (is equal (mapcar #'sx (w::demo-ast)) (mapcar #'sx (w::ast scratch)))
        (tui:dispatch-event ui (event '(:ctrl #\w)))
        (is = 1 (length (w::buffers ui)))
        (is eq nil (eq scratch (w::focused-buffer ui)))))))

(define-test literal-prefix-editing :parent editing
  (dolist (entry '(((#\- #\2) "-2" parse:integer-literal)
                   ((#\- #\a) "-A" parse:symbol-ref)
                   ((#\# #\x #\F) "#xF" parse:integer-literal)
                   ((#\# #\b #\1 #\2 #\0) "#b10" parse:integer-literal)
                   ((#\# #\* #\0 #\2 #\1) "#*01" parse:bitvector-literal)
                   ((#\# #\\ #\S #\p #\a #\c #\e) "#\\Space" parse:character-literal)
                   ((#\1 #\. #\2 #\d #\- #\3) "1.2d-3" parse:float-literal)))
    (destructuring-bind (keys expected type) entry
      (let ((ui (ui-for (parse:hole))))
        (apply #'press ui keys)
        (is equal expected (code ui))
        (is eq type (type-of (focused ui)))))))

(define-test editable-string-escapes :parent editing
  (let ((ui (ui-for (parse:hole))))
    (press ui #\" #\a :space #\" #\\ :enter)
    (is equal (format nil "a ~c~c~%" #\" #\\)
        (read-from-string (code ui)))
    (press ui :rubout)
    (is equal "a \"\\" (read-from-string (code ui)))))

(define-test editable-ratio-components :parent editing
  (let ((ui (ui-for "12")))
    (press ui #\/)
    (is eq 'parse:integer-hole (type-of (focused ui)))
    (is equal '(parse:denominator-node) (focus-path ui))
    (press ui #\3 #\. #\4)
    (is equal "12/34" (code ui))
    (press ui :rubout :rubout)
    (is eq 'parse:integer-hole (type-of (focused ui)))
    (press ui #\5)
    (is equal "12/5" (code ui)))
  (let ((ui (goto (ui-for "#xA/B") 'parse:denominator-node)))
    (press ui #\F)
    (is equal "#xA/BF" (code ui)))
  (let ((ui (goto (ui-for "1/2") 'parse:numerator-node)))
    (press ui :rubout)
    (is eq 'parse:integer-hole (type-of (focused ui)))

    (press ui #\3)
    (is equal "3/2" (code ui))))

(define-test ratio-edit-in-macro :parent editing
  (let ((ui (goto (ui-for "(when t 12)") '(parse:body 1))))
    (press ui #\/ #\2 #\3)
    (is equal "(WHEN T 12/23)" (code ui))

    (is eq (w::location-node (w::focus ui))
        (w::node-at (second (w::stack ui))))))

(define-test preserve-radix-prefix :parent editing
  (let ((ui (ui-for "#16rFF")))
    (press ui :rubout :rubout :rubout #\A)
    (is equal "#16rA" (code ui))))

(define-test array-reader-notation :parent editing
  (dolist (source '("#()" "#(1 2)" "#2A((1 2) (3 4))" "#0A1"))
    (is equal source (first (lines (ui-for source)))))
  (let ((ui (ui-for "#(1 2)")))
    (w::descend ui '(parse:elements 0))
    (press ui #\3)))

(define-test trailing-dot-integer-editing :parent editing
  (let ((ui (ui-for "12.")))
    (press ui #\3)
    (is equal "12.3" (code ui))
    (is eq 'parse:float-literal (type-of (focused ui)))))

(define-test trailing-dot-integer-to-ratio :parent editing
  (let ((ui (ui-for "12.")))
    (press ui #\/ #\5)
    (is equal "12/5" (code ui))))

(define-test edit-function-lambda :parent editing
  (let ((ui (goto (ui-for "#'(lambda (x) x)")
                  'parse:fun-designator 'parse:fun-code '(parse:body 0))))
    (press ui #\y)
    (is equal "(FUNCTION (LAMBDA (X) XY))" (code ui))
    (setf (w::completion-state ui) nil)))

(define-test render-setf-defun-name :parent editing
  (let ((ui (ui-for "(defun (setf foo) (v x) v)")))

    (goto ui 'parse:name)
    (press ui #\x)

    (is equal "(DEFUN (SETF FOOX) (V X) V)" (code ui))))

(define-test render-setf-defmethod-name :parent editing
  (let ((ui (ui-for "(defmethod (setf foo) :around (v (x t)) v)")))

    (goto ui 'parse:name)
    (press ui #\x)

    (is equal "(DEFMETHOD (SETF FOOX) AROUND (V (X T)) V)" (code ui))))

(define-test complete-function-designator :parent editing
  (let ((ui (goto (ui-for "(defvar *state* (function foo))")
                  '(parse:body 1) 'parse:fun-designator)))
    (press ui :rubout :rubout :rubout #\l #\a #\m #\b #\d #\a)
    (select-completion ui 'lambda)
    (press ui #\Newline)
    (is equal "(DEFVAR *STATE* (FUNCTION (LAMBDA (_) _)))" (code ui))
    (is eq 'parse:hole (type-of (focused ui)))
    (is eq t (not (null (lines ui)))))
  (let ((ui (goto (ui-for "(function foo)") 'parse:fun-designator)))
    (press ui :rubout :rubout :rubout #\c #\d #\r)
    (select-completion ui 'cdr)
    (press ui #\Newline)
    (is equal "(FUNCTION CDR)" (code ui))))

(define-test insert-funquote :parent editing
  (let ((ui (ui-for (parse:hole))))
    (press ui #\# #\')
    (is equal '(parse:fun-designator) (focus-path ui))
    (let ((op (parse:op (first (w::ast ui)))))
      (is eq t (typep op 'parse:reader-marker))
      (is eq 'function (parse:resolve op))))
  (let ((ui (goto (ui-for "'foo") 'parse:thing)))
    (press ui :rubout :rubout :rubout #\# #\' #\c #\a #\r)
    (is equal "(QUOTE (FUNCTION CAR))" (code ui))
    (is eq 'parse:ref-list (type-of (parse:thing (first (w::ast ui)))))
    (is eq t (not (null (lines ui))))))

(define-test qualified-symbol-input :parent editing
  (let* ((package (make-package (symbol-name (gensym "QUALIFIED-")) :use nil))
         (public (intern "PUBLIC" package))
         (private (intern "PRIVATE" package)))
    (unwind-protect
         (progn
           (export public package)
           (let ((ui (ui-for (parse:hole))))
             (loop for c across (package-name package) do (press ui c))
             (press ui #\:)
             (is eq package (parse:home-package (focused ui)))
             (is eq t (not (null (w::completion-state ui))))
             (press ui #\:)
             (is eq t (not (null (w::completion-state ui))))
             (press ui #\p #\r)
             (is equal "PR" (parse:name (focused ui)))

             (select-completion ui private)
             (press ui #\Newline)
             (is eq private (parse:resolve (focused ui)))))
      (delete-package package))))

(define-test completion-visible-symbols :parent editing
  (let* ((ui (ui-for "foo"))
         (symbols (w::completion-candidates ui)))
    (is eq t (vectorp symbols))
    (is eq t (not (null (find 'car symbols))))
    (is eq t (not (null (find 'completion-visible-symbols symbols)))
        "internal symbols of the buffer package are candidates")))

(define-test completion-existing-package-prefix :parent editing
  (let ((ui (ui-for "uncursed:rect")))
    (setf (w::buffer-package ui) (find-package :weave-tui))
    (is eq nil (parse::input-prefix (focused ui)))
    (press ui :rubout)
    (is equal "tui:rec" (first (lines ui)))
    (let ((candidates (w::candidates (w::completion-state ui))))
      (is eq t (not (null (find 'tui:rect candidates))))
      (loop for symbol across candidates
            do (is eq :external (nth-value 1 (find-symbol (symbol-name symbol) :uncursed)))))
    (is eq t (some (lambda (line) (alexandria:starts-with-subseq "tui:rec" line))
                   (rest (lines ui))))
    (let* ((cells (render-buffer ui))
           (style (tui::cell-style (aref cells 1 0))))
      (is eq t (tui-sys:boldp style)))))

(define-test completion-existing-internal-prefix :parent editing
  (let ((ui (ui-for "weave-parser::input-prefix")))
    (setf (w::buffer-package ui) (find-package :weave-tui))
    (press ui :rubout)
    (is equal "parse::input-prefi" (first (lines ui)))
    (is eq t (not (null (find 'parse::input-prefix
                              (w::candidates (w::completion-state ui))))))))

(define-test completion-edit-resets-selection :parent editing
  (let* ((ui (ui-for "rec"))
         (state (w::make-completion-state
                 :anchor (focused ui) :selection 2
                 :candidates (vector (make-symbol "RESPECT")
                                     (make-symbol "RECT") (make-symbol "REACT")))))
    (setf (w::completion-state ui) state)
    (press ui #\t)
    (let ((new (w::completion-state ui)))
      (is eq t (alexandria:set-equal
                '("RECT" "REACT" "RESPECT")
                (map 'list #'symbol-name (w::candidates new)) :test #'string=))
      (is = 0 (w::selection new))
      (is = 2 (w::selection state)))))

(define-test completion-wide-character-placement :parent editing
  (let* ((cells (w::make-cell-buffer 1 5))
         (tui::*put-buffer* cells)
         (state (w::make-completion-state :anchor (sym "界A") :candidates #("界A"))))
    (w::render-completion "界A" 0 state (tui:make-rect :x 0 :y 0 :rows 1 :cols 5))
    (is equal "a" (tui::cell-string (aref cells 0 2)))))

(define-test completion-ordered-subsequences :parent editing
  (is eq nil (w::completion-match-p "D-BIND" 'w::debug-conditions))
  (is eq nil (w::completion-match-p "D-BIND" 'alexandria-2:dim-in-bounds-p))
  (is eq nil (w::completion-match-p "ABB" "AB"))
  (is eq t (w::completion-match-p "ABB" "ABCB"))
  (is eq t (w::completion-match-p "" "ABC"))
  (let ((ui (ui-for (parse:hole))))
    (setf (w::buffer-package ui) (find-package :weave-tui))
    (loop for c across "d-bind" do (press ui c))
    (w::start-completion nil ui)
    (is eq t (not (null (find 'destructuring-bind
                              (w::candidates (w::completion-state ui))))))))

(define-test completion-automatic-and-enter :parent editing
  (dolist (key '(#\Newline))
    (let ((buffer (ui-for (parse:hole))))
      (press buffer #\c)
      (is eq t (not (null (w::completion-state buffer))))
      (press buffer #\a :rubout #\a)
      (select-completion buffer 'car)
      (press buffer key)
      (is equal "(CAR _)" (code buffer))
      (is eq nil (w::completion-state buffer)))))

(define-test completion-overlay-cycles-candidates :parent editing
  (let* ((buffer (ui-for "ca"))
         (ui (w::buffer-ui buffer)))
    (w::start-completion nil buffer)
    (render-buffer buffer)
    (let* ((state (w::completion-state buffer))
           (before (copy-seq (w::candidates state)))
           (path (focus-path buffer)))
      (multiple-value-bind (copies effects)
          (w::handle-ui-event ui (event '(:ctrl #\i)))
        (declare (ignore effects))
        (is = 0 (w::selection state))
        (is = 1 (w::selection (w::completion-state (first copies)))))
      (w::dispatch-ui-event ui (event '(:shift #\Tab)))
      (is = (1- (length before)) (w::selection (w::completion-state buffer)))
      (w::dispatch-ui-event ui (event '(:ctrl #\i)))
      (is = 0 (w::selection (w::completion-state buffer)))
      (is equalp before (w::candidates (w::completion-state buffer)))
      (is equal path (focus-path buffer))
      (setf (w::completion-state buffer)
            (w::make-completion-state :anchor (focused buffer) :candidates #()))
      (render-buffer buffer)
      (w::dispatch-ui-event ui (event '(:ctrl #\i)))
      (is = 0 (w::selection (w::completion-state buffer)))
      (is equal path (focus-path buffer)))))

(define-test completing-call-preserves-filled-arguments :parent editing
  (dolist (entry '(("(list a b)" "(CONS A B)")
                   ("(list a b c)" "(CONS A B C)")
                   ("(list a)" "(CONS A _)")))
    (destructuring-bind (source expected) entry
      (let ((ui (goto (ui-for source) 'parse:op)))
        (press ui :rubout :rubout :rubout :rubout #\c #\o #\n #\s)
        (select-completion ui 'cons)
        (press ui #\Newline)
        (is equal expected (code ui)))))
  (is = 0 (length (w::build-arglist 'list))))

(define-test anchored-line-comment-drawing :parent editing
  (let ((buffer (ui-for (format nil "; hidden~%#| hidden |#~%;; shown~%42"))))
    (is equal '("; hidden" "#| hidden |#" ";; shown" "42") (lines buffer))
    (is equal '("; hi" "#| h" ";; s" "42") (lines buffer :cols 4))
    (press buffer #\5)
    (is equal '("; hidden" "#| hidden |#" ";; shown" "425") (lines buffer)))
  (let ((buffer (ui-for (format nil "(progn~% ;; nested~% (print 1))"))))
    (lines buffer)))

(define-test edit-anchored-comment :parent editing
  (dolist (form '("42" "(when t 42)"))
    (let* ((buffer (ui-for (format nil "; hidden~%;; text~%~a" form)))
           (original (first (w::ast buffer)))
           (comment (second (parse::leading original))))
      (render-buffer buffer)
      (w::dispatch-ui-event (w::buffer-ui buffer) (event :up))
      (is eq comment (focused buffer))
      (is equal '((:comment parse::leading 1)) (focus-path buffer))
      (press buffer #\! :space #\x :rubout)
      (is equal ";; text! " (parse:str (focused buffer)))
      (is equal ";; text" (parse:str comment))
      (is eq nil (eq original (first (w::ast buffer))))
      (press buffer '(:alt #\p))
      (is equal nil (focus-path buffer))
      (press buffer '(:ctrl #\u)))))

(define-test comment-rubout-keeps-focusable-prefix :parent editing
  (let ((buffer (ui-for (format nil ";;x~%42"))))
    (render-buffer buffer)
    (w::dispatch-ui-event (w::buffer-ui buffer) (event :up))
    (press buffer :rubout :rubout)
    (is equal ";;" (parse:str (focused buffer)))
    (is equal '(";;" "42") (lines buffer))))

(define-test inside-comment-geometry :parent editing
  (let* ((buffer (ui-for (format nil "(#| block |# ;; line~%)")))
         (node (first (w::ast buffer))))
    (is = 2 (length (parse::inside node)))
    (is equal '("(#| block |# ;; line)") (lines buffer))
    (w::descend buffer '(:comment parse::inside 1))
    (press buffer #\!)
    (is equal ";; line!" (parse:str (focused buffer)))
    (is equal ";; line" (parse:str (second (parse::inside node))))))

(define-test trailing-comment-geometry :parent editing
  (dolist (source '("42" "(progn (print 1))"))
    (let* ((buffer (ui-for source))
           (node (first (w::ast buffer)))
           (before (lines buffer)))
      (setf (parse::trailing node)
            (list (make-instance 'parse::comment :kind :line :str "; tail")
                  (make-instance 'parse::comment :kind :block :str "#| block |#")))
      (is equal (append (butlast before)
                        (list (concatenate 'string (car (last before))
                                           " ; tail #| block |#")))
          (lines buffer))
      (is eq t (every (lambda (line) (<= (length line) 8)) (lines buffer :cols 8)))
      (w::descend buffer '(:comment parse::trailing 1))
      (press buffer #\x)
      (is eq :block (parse::kind (focused buffer))))))

(define-test completion-loaded-package-exports :parent editing
  (let* ((package (make-package (symbol-name (gensym "COMPLETION-")) :use nil))
         (public (intern "EXPORTED-COMPLETION-FIXTURE" package))
         (private (intern "PRIVATE-COMPLETION-FIXTURE" package))
         (empty (intern "" package)))
    (unwind-protect
         (progn
           (import 'car package)
           (export (list public empty 'car) package)
           (let* ((ui (ui-for "foo"))
                  (symbols (w::completion-candidates ui)))
             (is eq t (not (null (find public symbols))))
             (is eq nil (find private symbols))
             (is eq nil (find empty symbols))
             (is = 1 (count 'car symbols))
             (is eq t (w::completion-match-p "EXPORTED" public))))
      (delete-package package))))

(define-test completion-foreign-prefix-rendering :parent editing
  (let* ((package (make-package (symbol-name (gensym "PREFIX-")) :use nil))
         (symbol (intern "FOREIGN-CANDIDATE" package))
         (ui (ui-for "foo")))
    (unwind-protect
         (progn
           (export symbol package)
           (setf (w::completion-state ui)
                 (w::make-completion-state :anchor (focused ui)
                                          :candidates (vector symbol) :selection 0))
           (let ((expected (string-downcase
                            (format nil "~a:foreign-candidate" (package-name package)))))
             (is eq t (not (null (find expected (lines ui) :test #'equal)))))
           (let* ((cells (render-buffer ui))
                  (style (tui::cell-style (aref cells 1 0))))
             (is eq t (tui-sys:boldp style))))
      (delete-package package))))

(define-test local-call-space-after-expansion :parent editing
  (let ((ui (goto (ui-for "(labels ((fact () fact)) (fact 5))")
                  '(parse:funs 0 1) '(parse:body 0))))
    (press ui #\Newline)
    (is eq 'parse:op (car (last (focus-path ui))))
    (press ui #\Space)
    (is equal "(LABELS ((FACT () (FACT _))) (FACT 5))" (code ui))))

(define-test unqualified-completion-excludes-keywords :parent editing
  (let ((ui (ui-for "foo")))
    (is eq nil (find-if #'keywordp (w::completion-candidates ui)))))

(define-test hole-free-form-operator-focus :parent editing
  (dolist (source '("(when t 1)"))
    (let ((ui (ui-for source)))
      (w::focus-first-hole ui)
      (is equal '(parse:op) (focus-path ui))
      (is eq t (not (null (lines ui)))))))

(define-test lexical-operator-signatures :parent editing
  (let ((ui (goto (ui-for "(labels ((fact (n &optional acc) fact)) (fact 5))")
                  '(parse:funs 0 1) '(parse:body 0))))
    (press ui #\Newline)
    (is equal "(LABELS ((FACT (N &OPTIONAL ACC) (FACT _))) (FACT 5))" (code ui))
    (is equal "n" (parse:inlay (focused ui))))
  (let ((ui (goto (ui-for "(flet ((car (x y) x)) car)") '(parse:body 0))))
    (press ui #\Newline)
    (is equal "(FLET ((CAR (X Y) X)) (CAR _ _))" (code ui)))
  (let ((ui (goto (ui-for "(macrolet ((local-m (&whole whole &environment env x) x)) local-m)")
                  '(parse:body 0))))
    (is eq t (not (null (find 'local-m (w::completion-candidates ui)))))
    (press ui #\Newline)
    (is equal "(MACROLET ((LOCAL-M (&WHOLE WHOLE &ENVIRONMENT ENV X) X)) (LOCAL-M _))"
        (code ui))
    (is eq 'parse:macro-call (type-of (parse:node-at (second (w::stack ui)))))))

(define-test lexical-signature-scope-and-keywords :parent editing
  (let ((ui (goto (ui-for "(labels ((local-f (x &key y) local-f)) nil)")
                  '(parse:funs 0 1) '(parse:body 0))))
    (multiple-value-bind (signature lexicalp)
        (w::function-signature (focused ui) (w::stack ui) ui)
      (is eq t lexicalp)
      (is = 1 (weave-utils:lambda-list-section-start signature '(&key)))))
  (let ((ui (goto (ui-for "(flet ((car (x y) car)) nil)")
                  '(parse:funs 0 1) '(parse:body 0))))
    (is eq nil (nth-value 1
                 (w::function-signature (focused ui) (w::stack ui) ui))))
  (let ((ui (goto (ui-for "(labels ((car () car)) nil)")
                  '(parse:funs 0 1) '(parse:body 0))))
    (multiple-value-bind (signature lexicalp)
        (w::function-signature (focused ui) (w::stack ui) ui)
      (is eq nil signature)
      (is eq t lexicalp))))

(define-test quoted-sign-and-quasiquote-insertion :parent editing
  (dolist (marker '(#\' #\`))
    (let ((ui (ui-for (parse:hole))))
      (press ui marker #\+ #\Newline)
      (is eq '+ (parse:resolve (focused ui)))
      (is eq 'parse:unevaluated (w::locsort (w::focus ui))))
    (let ((ui (ui-for (parse:hole))))
      (press ui marker #\- #\1 #\2)
      (is eq 'parse:integer-literal (type-of (focused ui)))
      (is equal "-12" (parse:str (focused ui)))))
  (let ((ui (ui-for (parse:hole))))
    (press ui #\` #\` #\+ #\Newline)
    (is eq '+ (parse:resolve (focused ui)))
    (is eq t (not (null (lines ui))))))

(define-test completion-control-i-cycles :parent editing
  (let ((ui (ui-for "ca")))
    (w::start-completion nil ui)
    (setf (w::completion-state ui)
          (w::copy-completion-state (w::completion-state ui)
                                    :candidates #(car cdr) :selection 0))
    (is eq t (w::handle-completion-key nil (event '(:ctrl #\i)) ui))
    (is = 1 (w::selection (w::completion-state ui)))
    (press ui '(:ctrl #\i))
    (is = 0 (w::selection (w::completion-state ui)))))

(define-test insert-unquote-and-splicing :parent editing
  (dolist (splice '(nil t))
    (let ((ui (ui-for (parse:hole))))
      (press ui #\` #\( #\,)
      (when splice (press ui #\@))
      (is eq 'parse:eval-form (w::locsort (w::focus ui)))
      (press ui #\x)
      (is eq 'parse:symbol-ref (type-of (focused ui)))
      (is eq t (not (null (lines ui))))))
  (let ((ui (ui-for (parse:hole))))
    (press ui #\` #\` #\,)
    (is eq 'parse:unevaluated (w::locsort (w::focus ui)))
    (press ui #\,)
    (is eq 'parse:eval-form (w::locsort (w::focus ui)))))

(define-test rubout-at-toplevel :parent editing
  (flet ((codes (ui) (mapcar #'sx (w::ast ui))))
    (let ((ui (goto (ui-for (list (parse "(f 1)") (parse "(g 2)"))) 1)))
      (press ui :rubout)
      (is equal '("(F 1)" "_") (codes ui))
      (is equal '(1) (focus-path ui))
      (press ui :rubout)
      (is equal '("(F 1)") (codes ui)))
    (let ((ui (goto (ui-for (list (parse "(f 1)") (parse "(g 2)"))) 0)))
      (press ui :rubout :rubout)
      (is equal '("(G 2)") (codes ui)))
    (let ((ui (ui-for "(f 1)")))
      (press ui :rubout :rubout)
      (is equal '("_") (codes ui)))))

(define-test vector-literals-render-in-evaluated-positions :parent editing
  (dolist (source '("(let ((x #(1))) x)" "(let* ((x #(1 2))) x)" "(let () #(1))" "(f #(1))"
                    "(if #(1) a b)" "(setq x #(1))" "(flet ((f () #(1))) 1)"
                    "(defun g () #(1))" "(when a #(1))" "'#(1)" "(let ((x #())) x)"))
    (parachute:finish (lines (ui-for source)) "rendering ~a" source)))

(define-test vector-literals-own-their-elements :parent editing
  (flet ((check (source path keys code focus &optional rendered)
           (let ((ui (apply #'goto (ui-for source) path)))
             (parachute:finish (apply #'press ui keys) "~a in ~a" keys source)
             (is equal code (code ui) "~a in ~a" keys source)
             (is equal focus (focus-path ui) "~a in ~a" keys source)
             (when rendered
               (is equal rendered (first (lines ui :rows 2 :cols 30)) "~a in ~a" keys source)))))
    (check "(f #(1 2))" '((parse:body 0)) '((:alt #\n))
           "(F (1 2))" '((parse:body 0) (parse:elements 0)))
    (check "(f #(1 2))" '((parse:body 0)) '((:alt #\n) (:alt #\p))
           "(F (1 2))" '((parse:body 0)))
    (check "(let ((x #(1))) x)" '((parse:vars 0 1)) '((:alt #\n))
           "(LET ((X (1))) X)" '((parse:vars 0 1) (parse:elements 0)))
    (check "(f #(a b))" '((parse:body 0) (parse:elements 0)) '(:space)
           "(F (A _ B))" '((parse:body 0) (parse:elements 1)) "f #(a hole b)")
    (check "(f #(a b))" '((parse:body 0) :open) '(:space)
           "(F (_ A B))" '((parse:body 0) (parse:elements 0)) "f #(hole a b)")
    (check "(f #((x) b))" '((parse:body 0) (parse:elements 0)) '(:rubout)
           "(F (B))" '((parse:body 0) (parse:elements 0)) "f #(b)")
    (check "(f #(a b))" '((parse:body 0) (parse:elements 1)) '(:rubout :rubout)
           "(F (A))" '((parse:body 0) (parse:elements 0)) "f #(a)")
    (check "(f #(a))" '((parse:body 0) (parse:elements 0)) '(:rubout :rubout)
           "(F ())" '((parse:body 0) :open) "f #()")
    (check "(f #(a))" '((parse:body 0) (parse:elements 0)) '(:rubout :rubout :space)
           "(F (_))" '((parse:body 0) (parse:elements 0)) "f #(hole)")
    (check "(f #(a b))" '((parse:body 0) (parse:elements 0)) '(#\()
           "(F ((A _) B))" '((parse:body 0) (parse:elements 0 1)))
    (check "(f #(a b))" '((parse:body 0) (parse:elements 0)) '(#\c)
           "(F (AC B))" '((parse:body 0) (parse:elements 0)) "f #(ac b)")
    (check "(f #(1 2))" '((parse:body 0)) '(:rubout)
           "(F _)" '((parse:body 0)))))

(define-test rubout-replaces-binding-initializers-with-holes :parent editing
  (let ((ui (goto (ui-for "(let ((x 1) (y ())) x)") '(parse:vars 1 1))))
    (press ui :rubout)
    (is equal "(LET ((X 1) (Y _)) X)" (code ui)))
  (dolist (init '("()" "(g 1)" "'a" "#'f" "\"s\"" "#()" "#(1)"))
    (let ((ui (goto (ui-for (format nil "(let ((x ~a)) x)" init)) '(parse:vars 0 1))))
      (parachute:finish (press ui :rubout) "rubout on the initializer ~a" init)
      (is equal "(LET ((X _)) X)" (code ui) "rubout on the initializer ~a" init)
      (is equal '((parse:vars 0 1)) (focus-path ui)))))

(define-test rubout-binding-initializer-and-local-body :parent editing
  (dolist (operator '(let let*))
    (let ((ui (goto (ui-for (format nil "(~a ((a 1) (b 2)) 3)" operator))
                    '(parse:vars 0 1))))
      (press ui :rubout :rubout)
      (is equal (format nil "(~a ((A) (B 2)) 3)" (symbol-name operator)) (code ui))
      (is equal '( (parse:vars 0 0)) (focus-path ui))))
  (let ((ui (goto (ui-for "(macrolet ((m () 1 2)) (m))")
                  '(parse:macro-defs 0 1) '(parse:body 0))))
    (press ui :rubout :rubout)
    (is equal "(MACROLET ((M () 2)) (M))" (code ui))
    (press ui :rubout :rubout)
    (is equal "(MACROLET ((M () _)) (M))" (code ui))))

(define-test local-function-body-invariants :parent editing
  (dolist (operator '(flet labels macrolet))
    (let* ((slot (if (eq operator 'macrolet) 'parse:macro-defs 'parse:funs))
           (ui (goto (ui-for (format nil "(~a ((f () 1)) (f))" operator))
                     (list slot 0 1) '(parse:body 0))))
      (press ui :rubout :rubout)
      (is equal (format nil "(~a ((F () _)) (F))" (symbol-name operator)) (code ui))
      (press ui #\2)
      (is equal (format nil "(~a ((F () 2)) (F))" (symbol-name operator)) (code ui)))))

(define-test definition-body-hole-invariants :parent editing
  (dolist (operator '(defun defmacro defmethod))
    (let ((ui (goto (ui-for (format nil "(~a f () 1)" operator))
                    (if (eq operator 'defmacro) 'parse:macro-code 'parse:fun-code)
                    '(parse:body 0))))
      (press ui :rubout :rubout)
      (is equal (format nil "(~a F () _)" operator) (code ui))
      (press ui #\2)
      (is equal (format nil "(~a F () 2)" operator) (code ui)))))

(define-test string-internal-editing :parent editing
  (let ((ui (ui-for (parse:hole))))
    (press ui #\")
    (is equal '(0) (focus-path ui))
    (press ui #\a #\b :left-arrow #\x)
    (is equal "\"axb\"" (code ui))
    (press ui '(:ctrl #\b) :rubout)
    (is equal "\"xb\"" (code ui))
    (press ui '(:alt #\p) '(:alt #\n) :right-arrow :right-arrow #\z)
    (is equal "\"xbz\"" (code ui))
    (is equal '(3) (focus-path ui))))

(define-test string-cursor-view-and-boundaries :parent editing
  (let ((ui (ui-for (parse:hole))))
    (press ui #\" #\a)
    (render-buffer ui)
    (let* ((location (second (w::stack ui)))
           (node (w::node-at location))
           (view (gethash node (w::node-views ui)))
           (cursor (car (last (tui:children view)))))
      (is eq t (tui:focused cursor))
      (is eq t (not (null (tui:key-handler cursor))))
      (is eq nil (w::handle-key node cursor location ui (event :right-arrow)))
      (w::refocus ui 0)
      (is eq nil (w::handle-key node cursor location ui (event '(:ctrl #\b)))))))

(define-test string-child-without-goal :parent editing
  (let ((ui (ui-for "\"abcd\"")))
    (let ((before (focus-path ui)))
      (press ui '(:alt #\n))
      (is equal before (focus-path ui)))))

(define-test movement-enters-string-at-goal :parent editing
  (dolist (key '(#\n #\p #\b #\f))
    (let* ((backward (member key '(#\p #\b)))
           (ui (ui-for (mapcar #'parse
                              (if backward '("\"abcd\"" "x")
                                  '("x" "\"abcd\""))))))
      (goto ui (if backward 1 0))
      (render-buffer ui)
      (setf (w::goal-col ui) 3)
      (let ((view (gethash (focused ui) (w::node-views ui))))
        (funcall (gethash (event (list :ctrl key)) w::*default-key-handlers*) view ui))
      (is eq 'parse:string-literal (type-of (w::location-node (w::focus ui))))
      (is = (if (member key '(#\n #\p)) 2 4)
          (w::location-id (w::focus ui))))))

(define-test string-vertical-movement :parent editing
  (let ((ui (ui-for (write-to-string (format nil "abcd~%x~%abcd~%")))))
    (w::descend ui 2)
    (setf (w::goal-col ui) 3)
    (press ui '(:ctrl #\n))
    (is equal '(6) (focus-path ui))
    (press ui :down-arrow)
    (is equal '(10) (focus-path ui))
    (is = 3 (w::goal-col ui))
    (press ui :down-arrow)
    (is equal '(12) (focus-path ui))
    (render-buffer ui)
    (let ((node (w::location-node (w::focus ui))))
      (is eq nil (w::handle-key node nil (second (w::stack ui)) ui
                               (event '(:ctrl #\n)))))
    (press ui '(:ctrl #\p) :up-arrow :up-arrow)
    (is equal '(2) (focus-path ui))
    (render-buffer ui)
    (let ((node (w::location-node (w::focus ui))))
      (is eq nil (w::handle-key node nil (second (w::stack ui)) ui
                               (event :up-arrow))))))

(define-test movement-enters-string-from-below :parent editing
  (dolist (key '(:up-arrow (:ctrl #\p) (:ctrl #\b)))
    (dolist (value (list (format nil "ab~%cdef") (format nil "ab~%")))
      (let ((ui (ui-for (list (parse (write-to-string value)) (parse "x")))))
        (goto ui 1)
        (render-buffer ui)
        (setf (w::goal-col ui) 2)
        (let ((view (gethash (focused ui) (w::node-views ui))))
          (funcall (gethash (event key) w::*default-key-handlers*) view ui))
        (is = 1 (w::string-cursor-position
                 (w::location-node (w::focus ui)) (w::location-id (w::focus ui))))
        (when (equal key '(:ctrl #\p))
          (is = (if (char= (char value (1- (length value))) #\Newline) 3 5)
              (w::location-id (w::focus ui))))))))

(define-test string-horizontal-goal-drives-vertical-index :parent editing
  (let ((ui (goto (ui-for (format nil "(f ~s)" (format nil "abcdef~%abcdef")))
                  '(parse:body 0))))
    (w::descend ui 2)
    (press ui '(:ctrl #\f))
    (is = 3 (w::location-id (w::focus ui)))
    (let ((goal (w::goal-col ui)))
      (press ui '(:ctrl #\n))
      (is = 11 (w::location-id (w::focus ui)))
      (is = goal (w::goal-col ui))
      (press ui '(:ctrl #\p))
      (is = 3 (w::location-id (w::focus ui))))
    (press ui '(:ctrl #\b) '(:ctrl #\n))
    (is = 10 (w::location-id (w::focus ui)))
    (press ui '(:ctrl #\p))
    (is = 2 (w::location-id (w::focus ui)))))

(define-test space-propagates-from-quote-to-call :parent editing
  (let ((ui (goto (ui-for "(documentation 'test 1)")
                  '(parse:body 1))))
    (press ui :rubout)
    (goto ui '(parse:body 0) 'parse:thing)
    (let ((before (code ui))
          (history (history-length ui)))
      (press ui :space)
      (is equal before (code ui))
      (is equal '((parse:body 1)) (focus-path ui))
      (is = history (history-length ui))))
  (let ((ui (goto (ui-for "(list 'test)")
                  '(parse:body 0) 'parse:thing)))
    (press ui :space)
    (is equal "(LIST (QUOTE TEST) _)" (code ui))
    (is equal '((parse:body 1)) (focus-path ui))))

(define-test space-propagates-to-layout :parent editing
  (dolist (source '("(load-time-value 'test)" "(load-time-value 'test nil)"))
    (let ((ui (goto (ui-for source) 'parse:form 'parse:thing)))
      (press ui :space)
      (is equal '(parse:read-only-p) (focus-path ui))
      (is = 1 (length (w::ast ui)))))
  (let ((ui (goto (ui-for "(if 'test 1 2)") 'parse:test 'parse:thing)))
    (press ui :space)
    (is equal '(parse:then) (focus-path ui))))

(define-test search-follows-query-edits :parent editing
  (let* ((target (ui-for (mapcar #'parse '("(f 1)" "(g 2)" "(f 3)" "(g 4)"))))
         (ui (w::buffer-ui target)))
    (press target '(:ctrl #\s))
    (let ((search (w::focused-buffer ui)))
      (flet ((search-again ()
               (press search '(:ctrl #\s))
               (prog1 (focus-path target)
                 (setf (w::focused-buffer ui) search)))
             (set-query (source)
               (w::swap-node (w::focus search)
                             (parse:update (parse source) '(parse:body 0) (parse:hole))
                             search)))
        (set-query "(f x)")
        (is equal '(0) (search-again))
        (is equal '(2) (search-again))
        (set-query "(g x)")
        (is equal '(1) (search-again) "the first match of the edited query")
        (is equal '(3) (search-again))
        (w::swap-node (w::focus search) (parse "(g 4)") search)
        (is equal '(3) (search-again) "the edited query still matches the focus")
        (w::swap-node (w::focus search) (parse "(h 5)") search)
        (parachute:finish (search-again) "a query with no matches")
        (is equal '(3) (focus-path target))))))

(define-test macro-call-edits-match-their-new-contents :parent editing
  (flet ((query-matches (ui target)
           (parse::node-match (parse target) (first (w::ast ui)) 'parse:eval-form)))
    (let ((ui (goto (ui-for "(cond (x))") '(parse:body 0 0))))
      (w::swap-node (w::focus ui) (parse "(and e1 e2)") ui)
      (is equal "(COND ((AND E1 E2)))" (code ui))
      (is eq t (query-matches ui "(cond ((and e1 e2) nil))"))
      (is eq nil (query-matches ui "(cond (x 1))") "the replaced clause test"))
    (let ((ui (goto (ui-for "(cond (x))") '(parse:body 0 0))))
      (press ui :rubout #\( #\a #\n #\d :space #\e #\1 :space #\e #\2)
      (is equal "(COND ((AND E1 E2)))" (code ui))
      (is eq t (query-matches ui "(cond ((and e1 e2) nil))"))
      (is eq nil (query-matches ui "(cond ((and a b) 1))") "an intermediate state of the edit"))))

(define-test typed-symbols-resolve-their-package :parent editing
  (flet ((home (ui) (package-name (parse:home-package (focused ui)))))
    (let ((ui (goto (ui-for "(f x)") '(parse:body 0))))
      (press ui :rubout #\l #\i #\s #\t)
      (is equal "COMMON-LISP" (home ui) "an inherited name")
      (press ui #\x)
      (is equal "WEAVE-TESTS" (home ui) "a name not yet interned"))
    (let ((ui (ui-for (parse:hole))))
      (press ui #\c #\l #\- #\u #\s #\e #\r #\:)
      (is equal "COMMON-LISP-USER" (home ui) "an empty name after a package prefix")
      (press ui #\: #\c #\a #\r)
      (is equal "COMMON-LISP" (home ui) "a prefixed inherited name")
      (press ui #\x)
      (is equal "COMMON-LISP-USER" (home ui) "a prefixed name not yet interned"))
    (let ((ui (ui-for (parse:hole))))
      (press ui #\: #\t #\e #\s #\t)
      (is equal "KEYWORD" (home ui) "a keyword"))))

(define-test definition-names-render :parent editing
  (flet ((rendered (source) (lines (ui-for source) :rows 4 :cols 80)))
    (is equal '("defun foo" " (value x)" " value") (rendered "(defun foo (value x) value)"))
    (is equal '("defun (setf foo)" " (value x)" " value")
        (rendered "(defun (setf foo) (value x) value)"))
    (is equal '("defmacro foo" " (x)" " x") (rendered "(defmacro foo (x) x)"))
    (is equal '("defmethod foo :around" " ((x t))" " x")
        (rendered "(defmethod foo :around ((x t)) x)"))
    (is equal '("defmethod (setf selection)" " (value (buffer buffer))" " value")
        (rendered "(defmethod (setf selection) (value (buffer buffer)) value)"))
    (is equal '("defmethod (setf foo) :after" " (value x)" " value")
        (rendered "(defmethod (setf foo) :after (value x) value)"))))
