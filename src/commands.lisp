(in-package #:weave-tui)

;;; basic
;; ASSUME leaf nodes are non-overlapping
;; we index them into an array of blocks sorted by line then column
(defun build-atom-array (tree rows)
  "Coordinates produced are in staging coordinates."
  (let ((rows (make-array rows :initial-element (list))))
    (tui:view-traverse tree
     (lambda (view)
       (when (and (typep view 'ast-view) (hoverable view))
         (let ((rect (tui:rect view)))
           (push view (aref rows (tui:rect-y rect)))))
       t))
    (map-into rows
              (lambda (row)
                (sort row #'<
                      :key (lambda (v)
                             (tui:rect-x (tui:rect v)))))
              rows)))

(defun view-below (atom-array y col)
  "Takes a y-offset from 0 to rows (relative to staging coordinates),
this way it's possible to search the first row. `col' should indicate some preferred
column. Returns NIL if not found."
  ;; note: must bounds-check y first
  (let ((new-y (position-if-not #'null atom-array :start y)))
    (or new-y (return-from view-below nil))
    ;; if offset y has no views after it then we will find our current view
    (loop for view in (aref atom-array new-y)
          for x1 = (tui:rect-x (tui:rect view))
          for x2 = (tui:rect-x2 (tui:rect view))
          do (when (<= col x2)
               (loop-finish))
          finally (return view))))

(defun view-above (atom-array y col)
  "Same as `view-below'"
  (let ((new-y (position-if-not #'null atom-array :end y :from-end t)))
    (or new-y (return-from view-above nil))
    ;; if offset y has no views after it then we will find our current view
    (loop for view in (aref atom-array new-y)
          for x1 = (tui:rect-x (tui:rect view))
          for x2 = (tui:rect-x2 (tui:rect view))
          do (when (<= col x2)
               (loop-finish))
          finally (return view))))

(defun view-left (atom-array y x)
  (if-let (res
           (find-if (lambda (view)
                      (<= (tui:rect-x2 (tui:rect view)) x))
                    (aref atom-array y)
                    :from-end t))
    res ; most-positive-fixnum = very last
    (view-above atom-array y most-positive-fixnum)))

(defun view-right (atom-array y x)
  (if-let (res
           (find-if (lambda (view)
                      (<= x (tui:rect-x (tui:rect view))))
                    (aref atom-array y)))
    res
    (view-below atom-array (1+ y) 1)))

(defun string-index-at-column (node view buffer target-row)
  "Returns the boundary on `target-row' nearest the staging-relative goal column."
  (let ((column (- (goal-col buffer) (tui:rect-x (tui:rect view))))
        (best nil)
        (distance most-positive-fixnum))
    (loop for index from 0 to (length (parse::string-contents node))
          do (multiple-value-bind (row x)
                 (string-cursor-position node index)
               (when (> row target-row)
                 (return))
               (when (and (= row target-row) (< (abs (- x column)) distance))
                 (setf best index distance (abs (- x column))))))
    best))

(defun enter-string-at-column (node view buffer from-below)
  "Enters `node' on its last line if `from-below', otherwise its first."
  (let ((row (if from-below (count #\Newline (parse::string-contents node)) 0)))
    (descend buffer (string-index-at-column node view buffer row))))

(defun atom-move (view-finder view buffer)
  (end-selection-mode buffer)
  (let* ((rows (scroll-state-rows (scroll-state buffer)))
         (atom-array (build-atom-array (buffer-view buffer) rows))
         (this-rect (tui:rect view)))
    (multiple-value-bind (new-view new-goal)
        (funcall view-finder atom-array this-rect)
      (when new-view ; assumes atoms are all ast-views
        (setf (stack buffer) (view-stack new-view))
        (when new-goal
          (slog* (format nil "goal col is ~d" new-goal))
          (setf (goal-col buffer) new-goal))
        (let ((node (node-at (focus buffer))))
          (when (typep node 'parse:string-literal)
            (enter-string-at-column node
             new-view buffer
             (>= (tui:rect-y this-rect) (tui:rect-y2 (tui:rect new-view))))))))))

(defun move-down (view buffer)
  (atom-move (lambda (atom-array this-rect)
               (view-below atom-array (1+ (tui:rect-y this-rect)) (goal-col buffer)))
             view buffer))

(setf (gethash (tui-sys:make-event :kind #\n :controlp t) *default-key-handlers*)
      #'move-down)

(setf (gethash (tui-sys:make-event :kind :down-arrow) *default-key-handlers*) #'move-down)

(defun move-up (view buffer)
  (atom-move (lambda (atom-array this-rect)
               (view-above atom-array (tui:rect-y this-rect) (goal-col buffer)))
             view buffer))

(setf (gethash (tui-sys:make-event :kind #\p :controlp t) *default-key-handlers*) #'move-up)

(setf (gethash (tui-sys:make-event :kind :up-arrow) *default-key-handlers*) #'move-up)

;; (setf (gethash (tui-sys:make-event :kind #\e :controlp t) *default-key-handlers*)
;;       (lambda (&rest args)
;;         (declare (ignore args))
;;         (break)))
(defun move-left (view buffer)
  (atom-move (lambda (atom-array this-rect)
               (let ((view (view-left atom-array (tui:rect-y this-rect)
                                      (tui:rect-x this-rect))))
                 (values view
                         (when view
                           (tui:rect-x2 (tui:rect view))))))
             view buffer))

(setf (gethash (tui-sys:make-event :kind #\b :controlp t) *default-key-handlers*)
      #'move-left)

(setf (gethash (tui-sys:make-event :kind :left-arrow) *default-key-handlers*) #'move-left)

(defun move-right (view buffer)
  (atom-move (lambda (atom-array this-rect)
               (let ((view (view-right atom-array
                            (tui:rect-y this-rect) (tui:rect-x2 this-rect))))
                 (values view
                         (when view
                           (tui:rect-x2 (tui:rect view))))))
             view buffer))

(setf (gethash (tui-sys:make-event :kind #\f :controlp t) *default-key-handlers*)
      #'move-right)

(setf (gethash (tui-sys:make-event :kind :right-arrow) *default-key-handlers*) #'move-right)

(defun parent-stack (stack)
  "relies on ids being either 'symbol or ('symbol integer*) for list addressing.
Plain list bodies are skipped since they are never focused."
  (let* ((loc (car stack))
         (id (location-id loc)))
    (cond
      ((parse::comment-location-p id) (cdr stack))
      ((and (listp id)
            (listp (node-at (make-location :node (location-node loc) :id (parent-id id)))))
       (cdr stack))
      ((listp id)
       (cons (make-location :node (location-node loc) :id (parent-id id)) (cdr stack)))
      ;; do not reach toplevel
      ((= 1 (length stack)) nil)
      (t (cdr stack)))))

(defun goal-valid-p (buffer)
  "Can we still access the same children through the last saved goal?"
  (when-let (goal (car (goal-stacks buffer)))
    (let ((parent (parent-stack goal))
          (stack (stack buffer)))
      (and (= (length parent) (length stack)) (every #'location= parent stack)))))

(defun move-parent (buffer)
  (end-selection-mode buffer)
  (let ((old (stack buffer)))
    (when-let (new-stack (parent-stack old))
      (slog* `(moving to ,(butlast new-stack)))
      (setf (goal-stacks buffer)
            (cons old
                  (when (goal-valid-p buffer)
                    (goal-stacks buffer)))
            (stack buffer) new-stack))))

(defun move-child (buffer)
  "Steps back down into the goal child."
  (end-selection-mode buffer)
  (when (goal-valid-p buffer)
    (setf (stack buffer) (pop (goal-stacks buffer)))))

(setf (gethash (tui-sys:make-event :kind #\p :altp t) *default-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (move-parent buffer)))

(setf (gethash (tui-sys:make-event :kind #\n :altp t) *default-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (or (move-child buffer)
            (let ((loc (focus buffer)))
              (if (eq 'parse:eval-form (locsort loc))
                  (cond
                    ((member 'op (parse::location-slots (node-at loc)))
                     (descend buffer 'op))
                    ((member 'elements (parse::location-slots (node-at loc)))
                     (descend buffer '(elements 0))))
                  (let ((new-id (append (ensure-list (location-id loc)) '(0))))
                    (if (nth-value 1
                                   (locsort (make-location
                                             :node (location-node loc)
                                             :id new-id)))
                        (refocus buffer new-id)
                        (slog `(failed to descend ,loc ,new-id)))))))))

(setf (gethash (tui-sys:make-event :kind #\P :altp t) *default-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        ;; this is really a do-while idiom
        (prog1 (move-parent buffer)
          (loop for stack = (stack buffer)
                for parent-stack = (slog (parent-stack stack))
                while (and parent-stack (parse:form-p (node-at (car parent-stack))))
                do (move-parent buffer)
                finally (setf (stack buffer) stack)))))

;;; buffer
(defun add-buffer
  (ui &key (ast (list (hole))) (x 0) (y 0) source (package "CL-USER") floating)
  "Adds a buffer containing `ast' to `ui', optionally associated with `source'.
The anchor coordinates X, Y are absolute."
  (check-type ast cons)
  (let ((buffer (make-buffer
                 :buffer-ui ui
                 :buffer-state (make-buffer-state
                                :floating floating
                                :buffer-source (when source
                                                 (pathname source))
                                :buffer-x x
                                :buffer-y y
                                :buffer-package (or (find-package package)
                                                    (error "Unknown package ~s"
                                                           package))))))
    (setf (stack buffer) (list (make-location :node ast :id 0))
          (buffers ui) (append (buffers ui) (list buffer)))
    (unless (focused-buffer ui)
      (setf (focused-buffer ui) buffer))
    buffer))

;;; nodes
;;
;;; editing operations
;;
;; - a stack tracks locations from the focus outward to the indexed top-level form
;; - ast-delete/insert/replace are stack-respecting edit operations
;;
(defun commit-edit (buffer stack)
  (end-selection-mode buffer)
  (setf (stack buffer) stack)
  (focus buffer))

(defun save-history (buffer)
  (push (make-undo-state :stack (stack buffer)) (history buffer))
  (setf (future buffer) nil))

(defun undo (buffer)
  (unless (null (history buffer))
    (let ((prev (pop (history buffer))))
      (slog 'undo)
      (push (make-undo-state :stack (stack buffer)) (future buffer))
      (setf (stack buffer) (undo-state-stack prev)))))

(defun redo (buffer)
  (unless (null (future buffer))
    (let ((next (pop (future buffer))))
      (slog 'redo)
      (push (make-undo-state :stack (stack buffer)) (history buffer))
      (setf (stack buffer) (undo-state-stack next)))))

(setf (gethash (tui-sys:make-event :kind #\u :controlp t) *global-key-handlers*)
      (lambda (view buffer)
        view
        (undo buffer)))

(setf (gethash (tui-sys:make-event :kind #\r :controlp t) *global-key-handlers*)
      (lambda (view buffer)
        view
        (redo buffer)))

(defun ast-replace (loc updater buffer &optional (stack (stack buffer)))
  (if (and (typep (location-node loc) 'parse:macro-call)
           (not (parse::comment-location-p (location-id loc))))
      (replace-in-macro-call loc (funcall updater (node-at loc)) buffer)
      (commit-edit buffer (parse:rebuild-spine loc updater stack))))

(defun refocus (buffer id)
  "Moves the focus to another location in the node it is already within. Returns true."
  (end-selection-mode buffer)
  (let ((loc (make-location :node (location-node (focus buffer)) :id id)))
    (setf (stack buffer) (cons loc (cdr (stack buffer))))
    loc))

(defun descend (buffer id)
  "Moves the focus to a location-id inside the currently focused node. Returns true."
  (end-selection-mode buffer)
  (let ((loc (make-location :node (node-at (focus buffer)) :id id)))
    (push loc (stack buffer))
    loc))

(defun clear-function-indent-cache (stack buffer)
  "Clear entries in `stack' which should be no longer displayed."
  (dolist (loc stack)
    (let ((node (location-node loc))
          to-remove)
      (when (typep node 'parse:function-call)
        (maphash (lambda (k v)
                   (declare (ignore v))
                   (when (eq (car k) node)
                     (push k to-remove)))
                 (indent-cache buffer))
        ;; avoid iteration issues
        (dolist (k to-remove)
          (remhash k (indent-cache buffer)))))))

;; these two are the main entry points for editing
(defun swap-node (location newnode buffer)
  "saves undo history, removes spine from render cache. Returns the new focus."
  (when (eq (location-id location) :open)
    (setf location (second (member location (stack buffer) :test #'location=))))
  (when (or (null (edit-loc buffer)) (not (location= location (edit-loc buffer))))
    (save-history buffer))
  (clear-function-indent-cache (stack buffer) buffer)
  ;; perform the insertion
  (let ((newloc (if (and (typep (location-node location) 'parse:macro-call)
                         (not (parse::comment-location-p (location-id location))))
                    (replace-in-macro-call location newnode buffer)
                    (ast-replace location
                     (constantly newnode) buffer
                     (member-if (lambda (l)
                                  (eq (location-node location) (location-node l)))
                                (stack buffer))))))
    (setf (edit-loc buffer) newloc)))

(defun edit-list (loc updater focus-id buffer stack)
  "Replaces the list at `loc' using `updater' and focuses `focus-id'.
Removes spine from render cache. Returns true."
  (clear-function-indent-cache stack buffer)
  (if (typep (location-node loc) 'parse:macro-call)
      (replace-in-macro-call loc (funcall updater (node-at loc)) buffer focus-id)
      (progn
        (commit-edit buffer (parse:rebuild-spine loc updater stack))
        (refocus buffer focus-id))))

(defun ast-insert (item loc index buffer &optional (stack (stack buffer)) tail)
  "Focuses the inserted item, optionally descends the path `tail'. Returns true."
  (edit-list loc
             (lambda (body)
               (list-insert (elements body) item index))
             (reduce #'append-id (cons index tail) :initial-value (location-id loc)) buffer
             stack))

(defun ast-delete (loc index buffer &optional (stack (stack buffer)))
  "assumes that list has length > 1. Returns true."
  (edit-list loc
             (lambda (body)
               (list-remove (elements body) index))
             (append-id (location-id loc) (max 0 (1- index))) buffer stack))

(defun value-at-indices (loc indices)
  (let ((node (location-node loc))
        (list (node-at loc)))
    (assert (gen-list-p list))
    (if (typep node 'parse:macro-call)
        (reduce (lambda (value id)
                  (node-at (make-location :node value :id id)))
                (parse:path-at node
                               (reduce #'append-id indices
                                       :initial-value (location-id loc)))
                :initial-value node)
        (gen-tree-ref list indices))))

(defun insert-or-jump (loc index buffer stack &key (item (hole)) tail)
  "Moves to the hole at `index' of the list at `loc' and down the ids in `tail' if passed,
otherwise inserts `item' at `index' and focuses down `tail' within it. `stack' is the
part of the buffer stack starting from the node of `loc'. Returns true."
  (let ((indices (cons index tail)))
    (if (typep (value-at-indices loc indices) 'hole)
        (progn
          (setf (stack buffer) stack)
          (refocus buffer (reduce #'append-id indices :initial-value (location-id loc))))
        (progn
          (save-history buffer)
          (ast-insert item loc index buffer stack tail)))))

(defun positional-insert-hole (list-loc pattern index buffer stack)
  "Moves from `index' of the syntax list at `list-loc' to the next element, inserting a hole
only where `pattern' allows. Returns NIL at the end of a full list."
  (let ((length (length (elements (node-at list-loc))))
        (next (1+ index)))
    (cond
      ((or (null pattern) (parse:pattern-allows-insertion-p pattern length next))
       (insert-or-jump list-loc next buffer stack))
      ((< next length)
       (setf (stack buffer) stack)
       (refocus buffer (append-id (location-id list-loc) next))))))

(defun positional-delete-elt (list-loc pattern index buffer stack)
  "Attempts to delete at `index' of the syntax list at `list-loc' where `pattern' allows.
Returns true always, but will simply reset to a hole if deletion isn't allowed."
  (let ((list (node-at list-loc)))
    (if (or (null pattern)
            (parse:pattern-allows-deletion-p pattern (length (elements list)) index))
        (progn
          (save-history buffer)
          (ast-delete list-loc index buffer stack))
        (swap-node (car stack) (hole) buffer))))

(defun replace-in-macro-call (location newnode buffer &optional focus-id)
  "Replaces the syntax at `location' in a macro call, which may reparse part of it into a
form. Pop the cursor to the call's location so the parsed call can be inserted,
then descend to the original cursor position, or to the syntax at `focus-id' if given."
  (let* ((call (location-node location))
         (outer (cdr (member-if (lambda (l)
                                  (eq (location-node l) call))
                                (stack buffer)))))
    (multiple-value-bind (new-call path)
        (update call (location-id location) newnode)
      (commit-edit buffer (parse:rebuild-spine (car outer) (constantly new-call) outer))
      ;;
      (dolist (id
               (if focus-id
                   (parse:path-at new-call focus-id)
                   (or path ; translated path or vvv fast path
                       (list (location-id location)))))
        (push (make-location :node (node-at (focus buffer)) :id id) (stack buffer)))
      (focus buffer))))

(defun symbol-char-p (c)
  (or (alphanumericp c) (find c "+-*/=<>!?&%$_~^.:@[]{}")))

(defgeneric handle-key (node view location ui event)
  (:documentation "event is a uncursed key event. If this node is active then
adjust cursor state in the context, specialized for the `cursor'.
If this returns NIL, propagate up the cursor stack.")
  (:method (node view location context event)
    nil))

(defun hole-path (node id)
  "The path from `node' to the first hole at `id' or below it, entering only lists
addressed by indices."
  (let ((value (node-at (make-location :node node :id id))))
    (cond
      ((typep value 'hole) (list id))
      ((typep value 'parse:function-code)
       (when-let (path
                  (or (list-hole-path value 'lambda-list) (list-hole-path value 'body)))
         (cons id path)))
      ((and (consp id) (gen-list-p value)) (list-hole-path node id)))))

(defun list-hole-path (node id)
  (let ((value (node-at (make-location :node node :id id))))
    (assert (gen-list-p value))
    (loop for i below (length (elements value))
          thereis (hole-path node (append-id id i)))))

(defun focus-hole-in-slot (buffer)
  "Focuses the first hole at or below the focused location."
  (let* ((loc (focus buffer))
         (node (location-node loc))
         (id (location-id loc)))
    (when-let (path (if (symbolp id) (list-hole-path node id) (hole-path node id)))
      (refocus buffer (first path))
      (dolist (id (rest path))
        (descend buffer id)))))

(defun focus-first-hole (buffer)
  (let ((node (node-at (focus buffer))))
    (loop for (slot . kind) in (parse:form-slot-kinds (type-of node))
          do (when-let (path
                        (cond
                          ((not (slot-boundp node slot)) nil)
                          ((and (member kind
                                        '(&rest &body parse::&tree parse::&declarations))
                                (gen-list-p (node-at (make-location :node node :id slot))))
                           (list-hole-path node slot))
                          (t (hole-path node slot))))
               (dolist (id path)
                 (descend buffer id))
               (return))
          finally (when (or (typep node 'parse:function-call)
                            (typep node 'parse:macro-call))
                    (descend buffer 'op)))))

;; toplevel
(setf (gethash (tui-sys:make-event :kind #\space) *global-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (let ((stack (stack buffer)))
          (when (and (= (length stack) 1)
                     (not (typep (node-at (focus buffer))
                                 '(or parse:string-literal parse:character-literal))))
            (let* ((toplevel (car stack))
                   (i (location-id toplevel)))
              (assert (integerp i))
              (save-history buffer)
              (let ((newroot (list-insert (location-node toplevel) (hole) (1+ i))))
                (commit-edit buffer
                 (cons (make-location :node newroot :id (1+ i)) (rest stack)))))))))

;;; completion
(defun build-arglist
  (fname
   &optional old-body
             (arglist (when (fboundp fname)
                        (slynk-backend:arglist fname)))
             lexicalp)
  (let* ((required (nth-value 1
                              (lambda-list-section-start arglist
                               (set-difference lambda-list-keywords
                                '(&whole &environment)))))
         (count (if (and (not lexicalp) (eq fname '+)) 1 (length required))))
    (append old-body
            (loop for i from (length old-body) below count
                  for parameter = (nth i required)
                  collect (make-instance 'hole
                           :inlay (if (and parameter (symbolp parameter))
                                      (string-downcase parameter)
                                      "hole"))))))

(defun build-call (ref &optional old-body buffer)
  "ref must be a symbol-ref"
  (check-type ref parse:symbol-ref)
  (when buffer
    (multiple-value-bind (signature lexicalp)
        (function-signature ref (stack buffer) buffer)
      (when lexicalp
        (return-from build-call
         (parse::parse (apply #'ref-list (parse:copy-node ref)
                              (build-arglist (parse:resolve ref)
                               (mapcar (lambda (node)
                                         (parse:copy-syntax (parse:to-syntax node)))
                                       old-body)
                               signature t))
                       (environment-at-uncached (stack buffer)) #'parse::copy-anchors)))))
  (let ((fname (parse:resolve ref)))
    (if-let (expansion (gethash fname *default-expansions*))
      (let ((res (funcall expansion)))
        ;; res is owned, we may modify it
        ;; TODO make this a paste
        (block fill
          (parse:map-node res
                          (lambda (val id sort)
                            (declare (ignore val))
                            (case sort
                              (&body
                               (when old-body
                                 (setf res (update res id old-body)))
                               (return-from fill))
                              (parse:eval-form
                               (when old-body
                                 (setf res (update res id (pop old-body)))))))))
        res)
      (let ((syntax (apply #'ref-list (parse:copy-node ref)
                           (build-arglist fname
                            (mapcar (lambda (form)
                                      (parse:copy-syntax (parse:to-syntax form)))
                                    old-body)))))
        (handler-case (parse:parse-syntax syntax)
          (parse:ast-parse-error ()
            nil))))))

(defun expand-symbol (s buffer)
  "Expands the symbol-ref `s' to an appropriate operator call."
  (cond
    ((or (fboundp s) (nth-value 1 (function-signature s (stack buffer) buffer)))
     (let ((name-node (make-instance 'parse:symbol-ref
                       :name (symbol-name s)
                       :home-package (symbol-package s)))
           (sort (locsort (focus buffer))))
       (case sort
         (parse:eval-form
          (when-let (call (build-call name-node nil buffer))
            (swap-node (focus buffer) call buffer)
            (focus-first-hole buffer)))
         (parse:binder (swap-node (focus buffer) (parse:symbol-reify s) buffer))
         (parse:unevaluated
          (when-let (call (build-call name-node nil buffer))
            (swap-node (focus buffer) (parse:to-syntax call) buffer)
            (focus-first-hole buffer)))
         (parse:fun-designator
          (typecase (location-node (focus buffer))
            (parse:function-form
             (if (eq s 'lambda)
                 (progn
                   (swap-node (focus buffer) (build-call name-node nil buffer) buffer)
                   (focus-first-hole buffer))
                 (swap-node (focus buffer) name-node buffer)))
            (parse:function-call
             (when (eq (locsort (second (stack buffer))) 'parse:eval-form)
               (when-let (call
                          (build-call name-node
                           (body (location-node (focus buffer))) buffer))
                 (swap-node (second (stack buffer)) call buffer)
                 (focus-first-hole buffer))))))
         (t t))))
    ((gethash s *default-expansions*)
     (let ((focus (focus buffer)))
       ;; replace the whole parent function node if editing the name
       (swap-node (if (and (typep (location-node focus) 'parse:function-call)
                           (eq (location-id focus) 'op))
                      (second (stack buffer))
                      focus)
                  (funcall (gethash s *default-expansions*)) buffer))
     (focus-first-hole buffer))
    (t
     (swap-node (focus buffer)
                (make-instance 'parse:symbol-ref
                 :name (symbol-name s)
                 :home-package (symbol-package s))
                buffer)))
  (setf (completion-state buffer) nil)
  t)

(defun accept-completion (view buffer)
  (declare (ignore view))
  (when-let ((state (completion-state buffer)))
    (when (< (selection state) (length (candidates state)))
      (expand-symbol (aref (candidates state) (selection state)) buffer))))

(defun commit-quoted-sign (buffer)
  (let ((node (node-at (focus buffer))))
    (when (and (typep node 'hole)
               (member (text node) '("+" "-") :test #'string=)
               (eq (locsort (focus buffer)) 'parse:unevaluated)
               (some (lambda (location)
                       (typep (location-node location)
                              '(or parse:quote-form parse:quasiquote-form)))
                     (stack buffer)))
      (swap-node (focus buffer)
                 (make-instance 'parse:symbol-ref
                  :name (text node)
                  :home-package (find-package "CL"))
                 buffer))))

(setf (gethash (tui-sys:make-event :kind #\newline) *global-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (or (accept-completion nil buffer)
            (commit-quoted-sign buffer)
            (let ((node (node-at (focus buffer))))
              (when (typep node 'parse:symbol-ref)
                (let ((symbol (parse:resolve node)))
                  (when (and symbol
                             (or (fboundp symbol)
                                 (gethash symbol *default-expansions*)
                                 (nth-value 1
                                            (function-signature node
                                             (stack buffer) buffer))))
                    (expand-symbol symbol buffer))))))))

(setf (gethash (tui-sys:make-event :kind #\newline) *default-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (let ((ref (node-at (focus buffer))))
          (when (and (eq 'parse:eval-form (locsort (focus buffer)))
                     (or (typep ref 'parse:symbol-ref)
                         (trivia:match ref
                           ((hole :text (or (string (or #\+ #\-)))) t))))
            (when (typep ref 'hole)
              (setf ref
                    (make-instance 'parse:symbol-ref
                     :name (text ref)
                     :home-package (find-package "CL"))))
            ;;
            (when-let (call (build-call ref nil buffer))
              (swap-node (focus buffer) call buffer)
              (focus-first-hole buffer)
              t)))))

(setf (gethash (tui-sys:make-event :kind #\() *default-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (multiple-value-bind (sort thing)
            (locsort (focus buffer))
          (when (eq 'parse:eval-form sort)
            (swap-node (focus buffer)
                       (make-instance 'parse:function-call :op (hole) :body (list thing))
                       buffer)
            (descend buffer 'op)))))

(defun rubout-body-form (buffer)
  "Deletes a body hole."
  (let* ((location (focus buffer))
         (id (location-id location))
         (parent (location-node location)))
    (when (bodylike-id id)
      (let ((body-loc (make-location :node parent :id (parent-id id))))
        (save-history buffer)
        (if (< 1 (length (elements (node-at body-loc))))
            (ast-delete body-loc (id-index id) buffer)
            (edit-list body-loc
                       (lambda (body)
                         (list-remove (elements body) (id-index id)))
                       (move-back parent id) buffer (stack buffer)))))))

;; toplevel deletion
(setf (gethash (tui-sys:make-event :kind #\rubout) *default-key-handlers*)
      (lambda (view buffer)
        (declare (ignore view))
        (let* ((location (focus buffer))
               (id (location-id location)))
          ;; note: only integerp id is toplevel
          (when (integerp id)
            (cond
              ((and (typep (node-at location) 'hole) (< 1 (length (ast buffer))))
               (setf (stack buffer)
                     (list (make-location
                            :node (list-remove (ast buffer) id)
                            :id (max 0 (1- id))))))
              (t (swap-node location (hole) buffer)))))))

;;; literals
(defun start-literal (node location buffer c)
  "Convert generic holes to the appropriate literal type, returning true if converted."
  (let* ((prefix (text node))
         (new (cond
                ((string= prefix "#")
                 (case (char-downcase c)
                   (#\\ (make-instance 'parse:character-literal :str "#\\"))
                   (#\* (make-instance 'parse:bitvector-literal :str "#*"))
                   (#\'
                    (make-instance 'parse:function-form
                     :op (parse:symbol-reify 'function t)
                     :fun-designator (hole)))
                   ((#\b #\o #\x)
                    (make-instance 'parse:integer-literal
                     :radix (ecase (char-downcase c)
                              (#\b 2)
                              (#\o 8)
                              (#\x 16))
                     :str (strcat "#" (string c))))
                   (#\( (make-instance 'ref-list :kind :vector))
                   (otherwise nil)))
                ((find c "#+-") (hole (string c)))
                ((char= c #\") (make-instance 'parse:string-literal :str "\"\""))
                ((digit-char-p c)
                 (make-instance 'parse:integer-literal :str (strcat prefix (string c))))
                ((and (member prefix '("-" "+") :test #'string=) (symbol-char-p c))
                 (let ((name (string-upcase (strcat prefix (string c)))))
                   (make-instance 'parse:symbol-ref
                    :name name
                    :home-package (reresolve-package name (buffer-package buffer))))))))
    (when new
      (let ((funquotep (typep new 'parse:function-form)))
        (swap-node location
                   (if (and funquotep (eq (locsort location) 'parse:unevaluated))
                       (parse:to-syntax new)
                       new)
                   buffer)
        (when (typep new 'parse:string-literal)
          (descend buffer 0))
        (when funquotep
          (if (typep (node-at (focus buffer)) 'parse:function-form)
              (descend buffer 'parse:fun-designator)
              (refocus buffer (append-id (location-id (focus buffer)) 1)))))
      t)))

;;; holes
(defun insert-symbol (char location buffer)
  (let ((name (string-upcase char)))
    (swap-node location
               (make-instance 'parse:symbol-ref
                :name name
                :home-package (reresolve-package name (buffer-package buffer)))
               buffer))
  (start-completion nil buffer))

(defun quasiquote-depth (stack)
  "Counts reader quasiquotes surrounding the location at the top of `stack'."
  (let ((depth 0))
    (dolist (location (reverse stack) depth)
      (let ((node (location-node location))
            (id (location-id location)))
        (when (and (typep node 'parse:quasiquote-form)
                   (eq (if (consp id) (first id) id) 'thing))
          (incf depth))
        (when (and (consp id) (symbolp (first id)))
          (loop with prefix = (first id)
                for index in (rest id)
                for value = (node-at (make-location :node node :id prefix))
                do (when (and (eql index 1)
                              (typep value 'ref-list)
                              (typep (first (elements value)) 'parse:reader-marker))
                     (case (parse:resolve (first (elements value)))
                       ((eclector.reader:quasiquote) (incf depth))
                       ((eclector.reader:unquote eclector.reader:unquote-splicing)
                        (decf depth))))
                   (setf prefix (append-id prefix index))))))))

(defun unquote-marker (splice)
  (make-instance 'parse:reader-marker
   :name (if splice "UNQUOTE-SPLICING" "UNQUOTE")
   :home-package (find-package :eclector.reader)))

(defun splice-unquote (location buffer)
  "Turns the unquote around `location' into splicing, returning true if it did."
  (let ((id (location-id location)))
    (when (and (consp id) (eql (car (last id)) 1))
      (let* ((parent (make-location :node (location-node location) :id (parent-id id)))
             (form (node-at parent)))
        (when (and (typep form 'ref-list)
                   (typep (first (elements form)) 'parse:reader-marker)
                   (eq (parse:resolve (first (elements form))) 'eclector.reader:unquote))
          (swap-node parent (ref-list (unquote-marker t) (second (elements form))) buffer)
          (refocus buffer (append-id (location-id (focus buffer)) 1)))))))

(defmethod handle-key :around ((node hole) view location buffer event)
  (let ((c (tui-sys:event-kind event)))
    (cond
      ((and (is-regular-char-event event)
            (eql c #\,)
            (zerop (length (text node)))
            (plusp (quasiquote-depth (stack buffer))))
       (swap-node location (ref-list (unquote-marker nil) (hole)) buffer)
       (refocus buffer (append-id (location-id (focus buffer)) 1)))
      ((and (is-regular-char-event event)
            (eql c #\@)
            (zerop (length (text node)))
            (splice-unquote location buffer)))
      ((and (is-regular-char-event event)
            (eql c #\`)
            (member (locsort location) '(parse:eval-form parse:unevaluated)))
       (let ((quoted (make-instance 'parse:quasiquote-form
                      :op (parse:symbol-reify 'eclector.reader:quasiquote t)
                      :thing (hole))))
         (swap-node location
                    (if (eq (locsort location) 'parse:unevaluated)
                        (parse:to-syntax quoted)
                        quoted)
                    buffer)
         (if (typep (node-at (focus buffer)) 'parse:quasiquote-form)
             (descend buffer 'thing)
             (refocus buffer (append-id (location-id (focus buffer)) 1)))))
      ((and (is-regular-char-event event)
            (member (locsort location) '(parse:eval-form parse:unevaluated string))
            (start-literal node location buffer c)))
      (t (call-next-method)))))

(defmethod handle-key ((node hole) view location buffer event)
  (let ((c (tui-sys:event-kind event)))
    (when (is-regular-char-event event)
      (trivia:match (slog (locsort location))
        ((eql 'parse:binder)
         (when (and (symbol-char-p c) (not (digit-char-p c)))
           (let ((name (string-upcase c)))
             (swap-node location
                        (make-instance 'parse:symbol-ref
                         :name name
                         :home-package (reresolve-package name (buffer-package buffer)))
                        buffer))
           (start-completion nil buffer)))
        ((eql 'parse:eval-form)
         (cond
           ((and (char= c #\() (not (typep (location-node location) 'parse:macro-call)))
            (swap-node location (ref-list) buffer))
           ((and (symbol-char-p c) (not (digit-char-p c)))
            (insert-symbol c location buffer))
           ((digit-char-p c)
            (let ((newnode (make-instance 'parse:integer-literal :str (string c))))
              (swap-node location newnode buffer)))
           ((char= c #\')
            (let ((newnode (make-instance 'parse:quote-form
                            :op (parse:symbol-reify 'quote t)
                            :thing (hole))))
              (swap-node location newnode buffer)
              (focus-first-hole buffer)
              t))))
        ((or (eql 'parse:fun-designator) (eql 'parse:symbol-ref))
         (when (and (symbol-char-p c) (not (digit-char-p c)))
           (insert-symbol c location buffer)))
        ((eql 'parse:unevaluated)
         (cond
           ((char= c #\()
            (swap-node location (ref-list (hole)) buffer)
            (refocus buffer (append-id (location-id (focus buffer)) 0)))
           ((and (symbol-char-p c) (not (digit-char-p c)))
            (insert-symbol c location buffer))
           ((digit-char-p c)
            (swap-node location (make-instance 'parse:integer-literal :str (string c))
                       buffer))))))))

(defmethod handle-key ((node parse:integer-hole) view location buffer event)
  (declare (ignore view))
  (when (is-regular-char-event event)
    (let ((c (tui-sys:event-kind event)))
      (cond
        ((digit-char-p c (parse::radix node))
         (swap-node location
                    (make-instance 'parse:integer-literal
                     :radix (parse::radix node)
                     :str (strcat (text node) (string c)))
                    buffer))
        ((find c "+-")
         (swap-node location
                    (make-instance 'parse:integer-hole
                     :radix (parse::radix node)
                     :text (string c))
                    buffer))
        ((char= c #\Rubout)
         (unless (zerop (length (text node)))
           (swap-node location
                      (make-instance 'parse:integer-hole :radix (parse::radix node))
                      buffer))
         t)
        ;; eat invalid input before it propagates up
        (t t)))))

;;; literal
(defgeneric literal-input (node character)
  (:method ((node parse:literal) character)
    nil))

(defmethod literal-input ((node parse:string-literal) c)
  (let* ((*read-eval* nil)
         (value (read-from-string (parse:str node)))
         (new (if (char= c #\Rubout)
                  (subseq value 0 (max 0 (1- (length value))))
                  (strcat value (string c)))))
    (make-instance 'parse:string-literal :str (write-to-string new :escape t))))

(defmethod literal-input ((node parse:character-literal) c)
  (let ((s (parse:str node)))
    (make-instance 'parse:character-literal
     :str (if (char= c #\Rubout)
              (subseq s 0 (max 2 (1- (length s))))
              (strcat s (string c))))))

(defmethod literal-input ((node parse:bitvector-literal) c)
  (when (or (find c "01") (char= c #\Rubout))
    (let ((s (parse:str node)))
      (make-instance 'parse:bitvector-literal
       :str (if (char= c #\Rubout)
                (subseq s 0 (max 2 (1- (length s))))
                (strcat s (string c)))))))

(defmethod literal-input ((node parse:integer-literal) c)
  (let* ((s (parse:str node))
         (base (parse::radix node))
         (prefix-end (if (char= (char s 0) #\#)
                         (if-let (r (position #\r s :test #'char-equal))
                           (1+ r)
                           2)
                         0)))
    (cond
      ((and (find c "+-") (= (length s) prefix-end))
       (make-instance 'parse:integer-literal :radix base :str (strcat s (string c))))
      ((digit-char-p c base)
       (if (and (zerop prefix-end) (find #\. s))
           (make-instance 'parse:float-literal :str (strcat s (string c)))
           (make-instance 'parse:integer-literal :radix base :str (strcat s (string c)))))
      ((char= c #\Rubout)
       (let ((new (subseq s 0 (max prefix-end (1- (length s))))))
         (if (member new '("" "+" "-") :test #'string=)
             (make-instance 'parse:integer-hole :radix base :text new)
             (make-instance 'parse:integer-literal :radix base :str new))))
      ((and (zerop prefix-end)
            (find c ".eEsSfFdDlL")
            (not (and (char= c #\.) (find #\. s))))
       (make-instance 'parse:float-literal :str (strcat s (string c)))))))

(defmethod literal-input ((node parse:float-literal) c)
  (let ((s (parse:str node)))
    (cond
      ((or (digit-char-p c)
           (and (find c "+-") (find (char s (1- (length s))) "eEsSfFdDlL"))
           (and (find c "eEsSfFdDlL")
                (not (find-if (lambda (c)
                                (find c "eEsSfFdDlL"))
                              s)))
           (and (char= c #\.)
                (not (find #\. s))
                (not (find-if (lambda (c)
                                (find c "eEsSfFdDlL"))
                              s))))
       (make-instance 'parse:float-literal :str (strcat s (string c))))
      ((char= c #\Rubout)
       (let ((new (subseq s 0 (max 0 (1- (length s))))))
         (if (zerop (length new))
             (make-instance 'parse:integer-hole)
             (make-instance
              (if (find-if (lambda (c)
                             (find c ".eEsSfFdDlL"))
                           new)
                  'parse:float-literal
                  'parse:integer-literal)
              :str new)))))))

(defmethod handle-key ((node parse:string-literal) view location buffer event)
  (let* ((focus (focus buffer))
         (inside (eq (location-node focus) node))
         (value (parse::string-contents node)))
    (when inside
      (let* ((index (when inside
                      (location-id focus)))
             (key (tui-sys:event-kind event)))
        (cond
          ((or (equal event (tui-sys:make-event :kind :left-arrow))
               (equal event (tui-sys:make-event :kind #\b :controlp t))
               (equal event (tui-sys:make-event :kind :right-arrow))
               (equal event (tui-sys:make-event :kind #\f :controlp t)))
           (let* ((delta (if (member key '(:left-arrow #\b)) -1 1))
                  (next (+ index delta)))
             (when (<= 0 next (length value))
               (refocus buffer next)
               (setf (goal-col buffer) (+ (tui:rect-x (tui:rect view)) delta))
               t)))
          ((or (equal event (tui-sys:make-event :kind :up-arrow))
               (equal event (tui-sys:make-event :kind #\p :controlp t))
               (equal event (tui-sys:make-event :kind :down-arrow))
               (equal event (tui-sys:make-event :kind #\n :controlp t)))
           (let* ((row (string-cursor-position node index))
                  (target (+ row (if (member key '(:up-arrow #\p)) -1 1)))
                  (next (string-index-at-column node
                         (gethash node (node-views buffer)) buffer target)))
             (when next
               (refocus buffer next)
               t)))
          ((is-regular-char-event event)
           (unless (and (char= key #\Rubout) (zerop index))
             (let* ((deletep (char= key #\Rubout))
                    (next (if deletep (1- index) (1+ index)))
                    (new (strcat (subseq value 0 (if deletep (1- index) index))
                                 (if deletep "" (string key)) (subseq value index))))
               (when inside
                 (setf (stack buffer) (cdr (stack buffer))))
               (swap-node location
                          (parse::copy-anchors node
                           (make-instance 'parse:string-literal
                            :str (write-to-string new :escape t)))
                          buffer)
               (descend buffer next)))
           t))))))

(defmethod handle-key ((node parse:literal) view location buffer event)
  (declare (ignore view))
  (when (is-regular-char-event event)
    (let ((c (tui-sys:event-kind event)))
      (cond
        ((and (typep node 'parse:integer-literal)
              (char= c #\/)
              (member (locsort location) '(parse:eval-form parse:unevaluated)))
         (swap-node location
                    (make-instance 'parse:ratio-literal
                     :str ""
                     :numerator-node (if (ends-with #\. (parse:str node))
                                         (make-instance 'parse:integer-literal
                                          :radix (parse::radix node)
                                          :str (string-right-trim "." (parse:str node)))
                                         node)
                     :denominator-node (make-instance 'parse:integer-hole
                                        :radix (parse::radix node)))
                    buffer)
         (descend buffer 'parse:denominator-node))
        (t
         (when-let (new (literal-input node c))
           (when (and (eq (locsort location) 'parse:integer-literal)
                      (not (typep new '(or parse:integer-literal parse:integer-hole))))
             (return-from handle-key t))
           ;;
           (swap-node location
                      (if (and (typep new 'parse:integer-hole)
                               (not (eq (locsort location) 'parse:integer-literal)))
                          (hole (text new))
                          (parse::copy-anchors node new))
                      buffer)))))))

;;; comment
(defmethod handle-key ((node parse::comment) view location buffer event)
  (declare (ignore view))
  (when (is-regular-char-event event)
    (let* ((c (tui-sys:event-kind event))
           (text (parse:str node))
           (new (cond
                  ((char= c #\Rubout) (subseq text 0 (max 2 (1- (length text)))))
                  ((or (char= c #\Newline) (char= c #\Tab)) text)
                  (t (strcat text (string c))))))
      (unless (string= text new)
        (swap-node location
                   (make-instance 'parse::comment :kind (parse:kind node) :str new)
                   buffer))
      t)))

;;; symbols
(defun completion-candidates (buffer &optional (node (node-at (focus buffer))))
  "Collects accessible and globally exported symbols for unqualified name prefixes.
A package prefix on `node' restricts candidates to that package and visibility."
  (let* ((prefix (and (typep node 'parse:symbol-ref)
                      (symbol-ref-prefix node (buffer-package buffer))))
         (package (if prefix (parse:home-package node) (buffer-package buffer)))
         (result (make-array 0 :adjustable t :fill-pointer 0))
         (seen (make-hash-table :test #'eq)))
    ;;
    (flet ((collect (symbol)
             (when (and (plusp (length (symbol-name symbol))) (not (gethash symbol seen)))
               (setf (gethash symbol seen) t)
               (vector-push-extend symbol result))))
      (if prefix
          (when package
            (do-symbols (symbol package)
              (when (or (null prefix)
                        (eq (nth-value 1 (find-symbol (symbol-name symbol) package))
                            (if (ends-with-subseq "::" prefix) :internal :external)))
                (collect symbol))))
          ;; no prefix
          (progn
            (dolist (entry
                     (parse::function-bindings (environment-at-uncached (stack buffer))))
              (let ((name (ensure-car entry)))
                (when (and (typep name 'parse:symbol-ref) (parse:home-package name))
                  (collect (intern (parse:name name) (parse:home-package name))))))
            (dolist (loaded (list-all-packages))
              (do-symbols (symbol loaded)
                ;; collect exported or current-package internal symbols
                (unless (keywordp symbol)
                  (let ((status (nth-value 1 (find-symbol (symbol-name symbol) loaded))))
                    (when (or (eq status :external) (eq loaded package))
                      (collect symbol)))))))))
    result))

(defun lambda-list-parameter-location-p (location)
  (and (typep (location-node location) 'parse:function-code)
       (trivia:match (location-id location)
         ((list (eql 'lambda-list) (type integer)) t))))

(defparameter *rename-fail-ticks* 8)

(defmethod handle-key ((node parse:symbol-ref) view location buffer event)
  (declare (ignore view))
  (when (is-regular-char-event event)
    (let* ((name (parse:name node))
           (prefix (symbol-ref-prefix node (buffer-package buffer)))
           (home (if prefix (parse:home-package node) (buffer-package buffer)))
           (c (tui-sys:event-kind event)))
      (labels ((resolve-package-name (name)
                 (or (cdr (assoc name
                                 (slynk-backend:package-local-nicknames
                                  (buffer-package buffer))
                                 :test #'string-equal))
                     (let ((name (string-trim '(#\:) name)))
                       (if (emptyp name) (find-package "KEYWORD") (find-package name)))
                     home))
               (replace-ref (name home prefix &optional (refilter t))
                 (declare (ignore home))
                 (let ((new (make-instance 'parse:symbol-ref
                             :name name
                             :home-package (reresolve-package name
                                            (resolve-package-name prefix))
                             :input-prefix prefix)))
                   (swap-node location new buffer)
                   (setf (completion-state buffer)
                         (if (and (not refilter) (completion-state buffer))
                             (copy-completion-state (completion-state buffer)
                              :anchor new
                              :selection 0)
                             (make-completion-state
                              :anchor new
                              :candidates (completion-candidates buffer new))))
                   t)))
        (cond
          ((eq 'parse:binder (locsort location))
           (flet ((rename-edit (new-name)
                    (let* ((stack (stack buffer))
                           (path (parse:stack-to-path stack))
                           (newstack (handler-case (parse:rename-binder (parse:root stack)
                                                    path new-name)
                                       (parse:rename-error (e)
                                         (let* ((color #xdc322f)
                                                (node (parse:rename-error-node e))
                                                (ticks *rename-fail-ticks*))
                                           (push (cons node
                                                       (lambda ()
                                                         (if (= ticks 0)
                                                             :stopped
                                                             (lerp-from-black
                                                              (/ ticks *rename-fail-ticks*)
                                                              (tui-sys:red color)
                                                              (tui-sys:green color)
                                                              (tui-sys:blue color)))))
                                                 (node-highlighters buffer))
                                           (tui:schedule-timer (buffer-ui buffer)
                                            (tui:make-timer 0.1
                                             (lambda (tui)
                                               (decf ticks)
                                               (setf (needs-redisplay tui) t)
                                               (unless (= ticks 0)
                                                 0.1))))
                                           (when (eq :conflict
                                                     (parse:rename-error-reason e))
                                             (swap-node location
                                                        (make-instance 'parse:symbol-ref
                                                         :name new-name
                                                         :home-package (reresolve-package
                                                                        new-name
                                                                        (parse:home-package
                                                                         node)))
                                                        buffer))
                                           (return-from rename-edit t))))))
                      (clear-function-indent-cache (stack buffer) buffer)
                      ;; batch
                      (when (or (null (edit-loc buffer))
                                (not (location= location (edit-loc buffer))))
                        (save-history buffer))
                      ;; completion
                      (let ((new (node-at (car newstack))))
                        (setf (completion-state buffer)
                              (make-completion-state
                               :anchor new
                               :candidates (completion-candidates buffer (slog new)))))
                      ;;
                      (setf (edit-loc buffer) (car newstack))
                      (commit-edit buffer newstack))))
             (cond
               ((and (symbol-char-p c) (not (char= c #\:)))
                (rename-edit (format nil "~a~a" name (string-upcase c))))
               ((char= c #\Rubout)
                (let ((name (string name)))
                  (if (< 1 (length name))
                      (rename-edit (string-drop name 1))
                      (swap-node location (hole) buffer)))))))
          ((char= c #\:)
           (cond
             ((null prefix)
              (let ((package (resolve-package-name name)))
                (when package
                  (replace-ref "" package (strcat name ":")))))
             ((and (zerop (length name)) (not (ends-with-subseq "::" prefix)))
              (replace-ref "" home (strcat prefix ":"))))
           t)
          ((symbol-char-p c)
           (cond
             ((parse:unary-reader-marker-p node) nil)
             ((string= ":" name) ; keyword
              (replace-ref (string (char-upcase c)) (find-package "KEYWORD") ":"))
             (t (replace-ref (strcat name (string (char-upcase c))) home prefix nil))))
          ((char= c #\Rubout)
           (cond
             ((parse:unary-reader-marker-p node) nil)
             ((plusp (length name))
              (if (and (= 1 (length name)) (null prefix))
                  (swap-node location (hole) buffer)
                  (replace-ref (subseq name 0 (1- (length name))) home prefix)))
             ((and prefix (ends-with-subseq "::" prefix))
              (replace-ref "" home (subseq prefix 0 (1- (length prefix)))))
             (prefix
              (if (= 1 (length prefix))
                  (swap-node location (hole) buffer)
                  (progn
                    (replace-ref (subseq prefix 0 (1- (length prefix)))
                     (buffer-package buffer) nil)
                    (setf (completion-state buffer) nil)))
              t)))
          ((char= c #\')
           (let ((newnode (make-instance 'parse:quote-form
                           :op (parse:symbol-reify 'quote t)
                           :thing node)))
             (swap-node location newnode buffer))))))))

;;; functions
(defparameter *fun-key-handlers* (make-hash-table :test #'equal))

(defmethod handle-key ((node parse:function-call) view location buffer event)
  (when-let ((handler (gethash event *fun-key-handlers*))
             (stack (member node (stack buffer) :key #'location-node)))
    (if (equal event (tui-sys:make-event :kind #\space))
        (funcall handler buffer stack)
        (when (eq stack (stack buffer))
          (funcall handler buffer)))))

(setf (gethash (tui-sys:make-event :kind #\space) *fun-key-handlers*)
      (lambda (buffer &optional (stack (stack buffer)))
        (let* ((fun-loc (car stack))
               (fun-node (location-node fun-loc))
               (id (location-id fun-loc))
               (i (if (bodylike-id id) (1+ (id-index id)) 0)))
          (insert-or-jump (make-location :node fun-node :id 'body) i buffer stack))))

(setf (gethash (tui-sys:make-event :kind #\rubout) *fun-key-handlers*)
      (lambda (buffer)
        (let ((loc (focus buffer)))
          (when (eq 'body (parse:id-slot (location-id loc)))
            (if (typep (node-at loc) 'hole)
                (rubout-body-form buffer)
                (swap-node loc (hole) buffer)))
          t)))

(defun wrap-arith (op buffer)
  "take first arithmetic operator with greater precedence than `op'
if none, surround current atom"
  (when (eq (locsort (car (stack buffer))) 'parse:eval-form)
    (loop for stack = (stack buffer) then (cdr stack)
          for loc in (stack buffer)
          for node = (location-node loc)
          while (and (is-binop-call node)
                     (> (binop-precedence (op node)) (binop-precedence op)))
          finally (let ((sym (make-instance 'parse:symbol-ref
                              :name (symbol-name op)
                              :home-package (symbol-package op)))
                        (loc (car stack)))
                    (swap-node loc
                               (make-instance 'parse:function-call
                                :op sym
                                :body (list (node-at loc) (hole)))
                               buffer)
                    (descend buffer '(body 1)))
                  (return t))))

(loop for sym across *arb-arity-binops*
      for s = (string sym)
      do (when (= 1 (length (string s)))
           (setf (gethash (tui-sys:make-event :kind (char s 0) :altp t)
                          *global-key-handlers*)
                 ;; oops bug if we don't compute from s prior to its mutation by loop
                 (let ((sym* sym))
                   (lambda (view buffer)
                     (declare (ignore view))
                     (wrap-arith sym* buffer))))))

(defun start-completion (view buffer)
  (declare (ignore view))
  (let ((node (node-at (focus buffer))))
    (when (typep node 'parse:symbol-ref)
      (setf (completion-state buffer)
            (make-completion-state
             :anchor node
             :candidates (completion-candidates buffer node)))
      t)))

(defun cycle-completion (buffer backwards)
  (when-let (state (completion-state buffer))
    (let ((count (length (candidates state))))
      (when (plusp count)
        (setf (completion-state buffer)
              (copy-completion-state state
               :selection (mod (+ (selection state) (if backwards -1 1)) count)))))
    t))

(defun completion-tab-p (event)
  (and (not (or (tui-sys:event-altp event) (tui-sys:event-metap event)))
       (or (and (eql (tui-sys:event-kind event) #\Tab)
                (not (tui-sys:event-controlp event)))
           (and (tui-sys:event-controlp event)
                (member (tui-sys:event-kind event) '(#\i #\I))))))

(defun handle-completion-key (view event buffer)
  (declare (ignore view))
  (when buffer
    (cond
      ((completion-tab-p event) (cycle-completion buffer (tui-sys:event-shiftp event)))
      ((and (eql (tui-sys:event-kind event) #\Newline)
            (not (or (tui-sys:event-controlp event)
                     (tui-sys:event-altp event)
                     (tui-sys:event-metap event))))
       (accept-completion nil buffer)))))

(setf (gethash (tui-sys:make-event :kind #\i :controlp t) *global-key-handlers*)
      (lambda (view buffer)
        (or (cycle-completion buffer nil) (start-completion view buffer)))
      (gethash (tui-sys:make-event :kind #\Tab :shiftp t) *global-key-handlers*)
      (lambda (view buffer)
        (or (cycle-completion buffer t) (start-completion view buffer))))

;;; macros
(defparameter *macro-call-key-handlers* (make-hash-table :test #'equal))

(defmethod handle-key ((node parse:macro-call) view location buffer event)
  (declare (ignore view))
  (when-let ((handler (gethash event *macro-call-key-handlers*))
             (stack (member node (stack buffer) :key #'location-node)))
    (funcall handler stack buffer)))

(defun wrap-in-list (loc buffer stack)
  "Wraps the value at `loc' in a syntax list, adding a hole afterwards unless it is
already and focuses the hole. Saves history and returns true."
  (save-history buffer)
  (let ((holep (typep (node-at loc) 'hole)))
    (edit-list loc
               (lambda (thing)
                 (if holep (ref-list thing) (ref-list thing (hole))))
               (append-id (location-id loc) (if holep 0 1)) buffer stack)))

(defun macro-body-id-p (id)
  (and (consp id) (eq (car id) 'body)))

(setf (gethash (tui-sys:make-event :kind #\() *macro-call-key-handlers*)
      (lambda (stack buffer)
        (let ((loc (car stack)))
          (when (macro-body-id-p (location-id loc))
            (wrap-in-list loc buffer stack)))))

(setf (gethash (tui-sys:make-event :kind #\space) *macro-call-key-handlers*)
      (lambda (stack buffer)
        (let* ((loc (car stack))
               (node (location-node loc))
               (id (location-id loc)))
          (multiple-value-bind (list-id index)
              (cond
                ((eq id 'op) (values 'body 0))
                ((handle-focus-p buffer loc) (values id 0))
                (t (values (parent-id id) (1+ (lastcar id)))))
            (insert-or-jump (make-location :node node :id list-id) index buffer stack)))))

(setf (gethash (tui-sys:make-event :kind #\rubout) *macro-call-key-handlers*)
      (lambda (stack buffer)
        (let* ((loc (car stack))
               (id (location-id loc)))
          (when (macro-body-id-p id)
            (let ((parent (make-location :node (location-node loc) :id (parent-id id))))
              (save-history buffer)
              (if (= 1 (length (elements (node-at parent))))
                  (edit-list parent (constantly nil)
                             (if (eq (location-id parent) 'body)
                                 'op
                                 ;; focus a nested list
                                 (location-id parent))
                             buffer stack)
                  (ast-delete parent (lastcar id) buffer stack)))))))

;;; arbitrary
(defparameter *layout-key-handlers* (make-hash-table :test #'equal)
  "Map from event to callbacks (layout, child-stack, buffer) -> bool whether to propagate.")

(defmethod handle-key ((node parse:irregular-form) view location buffer event)
  (declare (ignore view))
  (when-let ((layout (gethash (type-of node) *layouts*))
             (handler (gethash event *layout-key-handlers*))
             (stack (member node (stack buffer) :key #'location-node)))
    (when (or (equal event (tui-sys:make-event :kind #\space))
              (eq stack (stack buffer))
              (and (eq stack (cdr (stack buffer)))
                   (eq (location-id (focus buffer)) :open)))
      (funcall handler layout stack buffer))))

(defun copy-with-slot (node slot &optional (value nil valuep))
  "Copies `node' with `slot' bound to `value' (unbound if no value provided)."
  (parse::copy-anchors node
   (apply #'make-instance (type-of node)
          :op (op node)
          (append (when valuep
                    (list (make-keyword slot) value))
                  (loop for (other) in (remove-duplicates
                                        (parse:form-slot-kinds (type-of node))
                                        :key #'car)
                        when (and (not (eq other slot)) (slot-boundp node other))
                        append (list (make-keyword other) (slot-value node other)))))))

(defun layout-erase (layout stack buffer)
  "Deletes the focused element of a list slot, or restores the slot to its template."
  (let* ((loc (car stack))
         (node (location-node loc))
         (id (location-id loc))
         (slot (ensure-car id))
         (template (layout-template layout slot)))
    (cond
      ((and (symbolp id)
            (eq (slot-kind layout slot) '&optional)
            (typep (node-at loc) 'hole)
            (loop for (later . kind) in (cdr (member slot
                                                     (parse:form-slot-kinds (type-of node))
                                                     :key #'car))
                  never (and (eq kind '&optional) (slot-boundp node later))))
       (swap-node (second stack) (copy-with-slot node slot) buffer)
       (descend buffer (move-back (node-at (focus buffer)) slot)))
      ((and (consp id)
            (= (length id) 3)
            (typep (node-at loc) 'hole)
            (when-let (pattern (parse:rest-element-pattern node slot (second id)))
              (parse:pattern-allows-deletion-p pattern
               (length (elements (node-at (make-location :node node :id (parent-id id)))))
               (third id))))
       (save-history buffer)
       (ast-delete (make-location :node node :id (parent-id id)) (third id) buffer stack))
      ((and (consp id) (= (length id) 3) (eq 'parse:eval-form (locsort loc)))
       (swap-node loc (hole) buffer))
      (template
       (let ((rest-loc (make-location :node node :id slot)))
         (flet ((reset ()
                  (save-history buffer)
                  (edit-list rest-loc (constantly (list (funcall template)))
                             (append-id slot 0) buffer stack)
                  (focus-hole-in-slot buffer)
                  t))
           (cond
             ((symbolp id) (reset))
             ((or (= 2 (length id)) (= 3 (length id)))
              (if (= 1 (length (elements (node-at rest-loc))))
                  (reset)
                  (progn
                    (save-history buffer)
                    (ast-delete rest-loc (second id) buffer stack))))))))
      ((member (slot-kind layout slot) '(parse::&tree parse::&declarations))
       (rubout-tree-slot loc stack buffer)))))

(defun layout-insert-jump (layout stack buffer)
  "Graphically inserts after, or jumps to the next adjacent hole."
  (let* ((loc (car stack))
         (node (location-node loc))
         (id (location-id loc))
         (slot (ensure-car id))
         (next (when (symbolp id)
                 (find-if (lambda (next)
                            (or (not (eq (slot-kind layout next) 'parse::&declarations))
                                (funcall next node)))
                          (cdr (member id (layout-slots layout))))))
         (template (layout-template layout slot)))
    (cond
      ((handle-focus-p buffer loc)
       (let ((item (if template (funcall template) (hole))))
         (insert-or-jump loc
          0 buffer stack
          :item item
          :tail (when (typep item 'ref-list)
                  '(0)))))
      (next
       (let ((next-loc (make-location :node node :id next))
             (next-template (layout-template layout next)))
         (cond
           ((not (slot-boundp node next))
            (swap-node (second stack)
                       (copy-with-slot node
                        next (if next-template (funcall next-template) (hole)))
                       buffer)
            (descend buffer next))
           ((and (member (cdr (assoc next (parse:form-slot-kinds (type-of node))))
                         '(&rest &body parse::&tree parse::&declarations
                           parse::&rest-qualifiers))
                 (gen-list-p (node-at next-loc)))
            (insert-or-jump next-loc
             0 buffer stack
             :item (if next-template (funcall next-template) (hole))))
           (t
            (setf (stack buffer) stack)
            (refocus buffer next)))))
      ;; list insertions
      ((and template (consp id))
       (let ((rest-loc (make-location :node node :id slot))
             (nested (typep (funcall template) 'ref-list)))
         (case (length id)
           (2
            (if nested ; e.g. (body i), or (rest i) which needs traverse
                (insert-or-jump rest-loc
                 (1+ (second id)) buffer stack
                 :item (funcall template)
                 :tail '(0))
                (insert-or-jump rest-loc (1+ (second id)) buffer stack)))
           (3
            (or (positional-insert-hole
                 (make-location :node node :id (list slot (second id)))
                 (parse:rest-element-pattern node slot (second id)) (third id) buffer
                 stack)
                (insert-or-jump rest-loc
                 (1+ (second id)) buffer stack
                 :item (funcall template)
                 :tail '(0))))
           (t (slog* (format nil "no space action for ~a" (length id)))))))
      ((and (member (slot-kind layout slot) '(parse::&tree parse::&declarations))
            (consp id))
       (insert-or-jump (make-location :node node :id (parent-id id))
        (1+ (lastcar id)) buffer stack)))))

(defun layout-wrap (layout stack buffer)
  "Wraps the focused part of an unevaluated slot in a syntax list."
  (let ((loc (car stack)))
    (when (member (slot-kind layout (ensure-car (location-id loc)))
                  '(parse::&tree parse::&declarations))
      (wrap-in-list loc buffer stack))))

(setf (gethash (tui-sys:make-event :kind #\rubout) *layout-key-handlers*) 'layout-erase
      (gethash (tui-sys:make-event :kind #\space) *layout-key-handlers*)
      'layout-insert-jump
      (gethash (tui-sys:make-event :kind #\() *layout-key-handlers*) 'layout-wrap)

(defun under-qq-reader-wrapper-p (node id)
  (and (not (symbolp id))
       (let ((ref (parse:get-location node (parent-id id))))
         (and (gen-list-p ref) (parse:unary-reader-marker-p (parse:gen-car ref))))))

(defun outer-qq-reader-wrapper-id (node id)
  (if (under-qq-reader-wrapper-p node id)
      (outer-qq-reader-wrapper-id node (parent-id id))
      id))

(defmethod handle-key ((node parse:quasiquote-form) view location buffer event)
  (when (is-regular-char-event event)
    ;; cannot expose unevaluated source into a parent evaluated location
    (when-let ((stack (member node (stack buffer) :key #'location-node)))
      (let* ((loc (car stack))
             (id (location-id loc)))
        (unless (eq id 'op)
          (case (tui-sys:event-kind event)
            (#\space
             (let ((id (outer-qq-reader-wrapper-id node id)))
               (when (consp id)
                 (insert-or-jump (make-location :node node :id (parent-id id))
                  (1+ (lastcar id)) buffer stack))))
            (#\rubout
             (cond
               ((not (under-qq-reader-wrapper-p node id))
                (rubout-tree-slot loc stack buffer))
               ((zerop (id-index id))
                (let ((wrapper (make-location :node node :id (parent-id id))))
                  (swap-node wrapper (second (elements (node-at wrapper))) buffer)))
               ((typep (node-at loc) 'hole)
                (rubout-tree-slot
                 (make-location :node node :id (outer-qq-reader-wrapper-id node id))
                 stack buffer))
               ;; under marker
               (t (swap-node loc (hole) buffer))))
            (#\(
             (unless (eq (locsort loc) 'parse:eval-form)
               (wrap-in-list loc buffer stack)))))))))

;;; lambdas
(defparameter *fun-code-key-handlers* (make-hash-table :test #'equal))

(defmethod handle-key ((node parse:function-code) view location buffer event)
  (declare (ignore view))
  (when-let ((handler (gethash event *fun-code-key-handlers*))
             (stack (member node (stack buffer) :key #'location-node)))
    (funcall handler stack buffer)))

(setf (gethash (tui-sys:make-event :kind #\space) *fun-code-key-handlers*)
      (lambda (stack buffer)
        (let* ((loc (car stack))
               (node (location-node loc)))
          (labels ((insert-into (id index)
                     (insert-or-jump (make-location :node node :id id) index buffer stack))
                   (parameter-insert (path)
                     (if (= 1 (length path))
                         (insert-into 'lambda-list (1+ (first path)))
                         (or (positional-insert-hole
                              (make-location
                               :node node
                               :id (cons 'lambda-list (slog (butlast path))))
                              (parse:lambda-list-element-pattern (lambda-list node)
                               (parse::lambda-list-kind node) (butlast path))
                              (lastcar path) buffer stack)
                             (parameter-insert (butlast path))))))
            (trivia:cmatch (location-id loc)
              ((list* (eql 'decls) path)
               (insert-into (parent-id (location-id loc)) (1+ (lastcar path))))
              ((eql 'lambda-list)
               (if (or (emptyp (elements (parse:get-location node 'lambda-list)))
                       (not (eq stack (stack buffer))))
                   (insert-into 'lambda-list 0)
                   (insert-into 'body 0)))
              ((list* (eql 'lambda-list) path) (parameter-insert path))
              ((eql 'docstring) (insert-into 'body 0))
              ((list (eql 'body) (and (type integer) i)) (insert-into 'body (1+ i))))))))

(setf (gethash (tui-sys:make-event :kind #\() *fun-code-key-handlers*)
      (lambda (stack buffer)
        (let ((loc (car stack)))
          (trivia:match (location-id loc)
            ((list* (eql 'decls) _) (wrap-in-list loc buffer stack))
            ((trivia:guard (list* (eql 'lambda-list) path)
              (and path (every #'integerp path)
               (parse:lambda-list-wrap-p (location-node loc) path)))
             (save-history buffer)
             (edit-list loc
                        (lambda (param)
                          (ref-list param (hole)))
                        (append-id (location-id loc) 1) buffer stack))))))

(defun rubout-tree-slot (loc stack buffer &optional focus-id)
  "Deletes at `loc', keeping focus valid when a declaration list becomes empty.
Returns true."
  (save-history buffer)
  (let* ((id (location-id loc))
         (node (location-node loc)))
    (if (consp id)
        (let* ((parent-id (parent-id id))
               (parent (make-location :node node :id parent-id)))
          (if (= 1 (length (elements (node-at parent))))
              (edit-list parent (constantly nil)
                         (if (eq parent-id 'decls)
                             (move-back node parent-id)
                             (or focus-id parent-id))
                         buffer stack)
              (ast-delete parent (lastcar id) buffer stack)))
        (swap-node loc (hole) buffer))))

(setf (gethash (tui-sys:make-event :kind #\rubout) *fun-code-key-handlers*)
      (lambda (stack buffer)
        (let* ((loc (car stack))
               (node (location-node loc))
               (ll-loc (make-location :node node :id 'lambda-list)))
          (trivia:match (location-id loc)
            ((list (eql 'body) (type integer))
             (when (location= loc (focus buffer))
               (if (and (= (length (body node)) 1) (typep (node-at loc) 'hole))
                   t
                   (rubout-body-form buffer))))
            ((list* (eql 'decls) _) (rubout-tree-slot loc stack buffer))
            ((eql 'lambda-list)
             (save-history buffer)
             (swap-node ll-loc (ref-list) buffer))
            ((list* (eql 'lambda-list) path)
             (save-history buffer)
             (let ((parent-id (butlast path)))
               (if (null parent-id)
                   (if (= 1 (length (elements (node-at ll-loc))))
                       (swap-node ll-loc (ref-list) buffer)
                       (rubout-body-form buffer))
                   (positional-delete-elt
                    (make-location :node node :id (cons 'lambda-list parent-id))
                    (parse:lambda-list-element-pattern (lambda-list node)
                     (parse::lambda-list-kind node) parent-id)
                    (lastcar path) buffer stack))))))))

;; () and vectors
(defmethod handle-key ((node ref-list) view location buffer event)
  (when (eq 'parse:eval-form (locsort location))
    (when-let ((stack (member node (stack buffer) :key #'location-node)))
      (let* ((loc (car stack))
             (id (location-id loc)))
        (case (tui-sys:event-kind event)
          (#\space
           (cond
             ((eq id :open)
              (swap-node (second stack)
                         (make-instance 'ref-list
                          :elements (cons (hole) (elements node))
                          :kind (parse:kind node))
                         buffer)
              (descend buffer '(elements 0)))
             ((consp id)
              (insert-or-jump (make-location :node node :id (parent-id id))
               (1+ (lastcar id)) buffer stack))))
          (#\rubout
           (unless (eq id :open)
             (rubout-tree-slot loc
              stack buffer
              (when (= 1 (length (elements node)))
                :open))))
          (#\( (wrap-in-list loc buffer stack)))))))

;;; misc
;; TODO inspector
(defun reify (object)
  (typecase object
    ((or number string character bit-vector)
     (parse:reader-literal object (write-to-string object :escape t)))
    (list
     (make-instance 'parse:quote-form
      :op (parse:symbol-reify 'quote t)
      :thing (apply #'ref-list (mapcar #'reify object))))
    (boolean
     (make-instance 'parse:symbol-ref
      :home-package #.(find-package "CL")
      :name (princ-to-string object)))
    (t (ref-list))))

;; TODO capture i/o using gray streams
;; TODO intern permanently symbols used in toplevel definitions
(setf (gethash (tui-sys:make-event :kind #\e :altp t) *global-key-handlers*)
      (lambda (view buffer)
        (let ((stack (stack buffer))
              (rect (staging-to-absolute-coordinates ; screen-absolute coordinates
                     (tui:rect view)
                     (scroll-state-viewport (scroll-state buffer)) (buffer-rect buffer))))
          (handler-bind ((warning #'muffle-warning))
            (let ((interned (make-array 0 :fill-pointer t :adjustable t)))
              (let* ((raw (parse::strip-wrappers (parse:to-syntax (node-at (car stack)))
                           interned))
                     (res (let ((*standard-output* (make-broadcast-stream)))
                            (eval (slog raw)))))
                (slog* (format nil "eval produced ~a" res))
                (add-buffer (buffer-ui buffer)
                 :ast (list (reify res))
                 :floating t
                 :package (buffer-package buffer)
                 :x (tui:rect-x2 rect)
                 :y (tui:rect-y rect))))))))

;; search
(defun open-search-buffer (view buffer)
  (let ((ui (buffer-ui buffer))
        (rect (staging-to-absolute-coordinates ; screen-absolute coordinates
               (tui:rect view)
               (scroll-state-viewport (scroll-state buffer)) (buffer-rect buffer))))
    (let ((buffer (add-buffer (buffer-ui buffer)
                   :floating t
                   :package (buffer-package buffer)
                   :x (tui:rect-x2 rect)
                   :y (tui:rect-y rect))))
      (change-class (buffer-state buffer)
       'search-state
       :search-buffer-id (buffer-id (focused-buffer ui)))
      (setf (focused-buffer ui) buffer)
      t)))

(defun search-forwards (buffer)
  "Takes a search buffer, wrapping if reaching the bottom of the document.
Refreshes from the beginning if an edit has taken to either the target buffer or
the search query since the last search, displacing the focus."
  (let* ((ui (buffer-ui buffer))
         (target-buffer (find (search-buffer-id buffer) (buffers ui) :key #'buffer-id)))
    (or target-buffer (error "no search target?"))
    (setf (focused-buffer ui) target-buffer)
    ;; refresh results when either searchbar or target buffer edited
    (let ((target-cache (search-target-ast-cache buffer)))
      (if (and (eq (search-ast-cache buffer) (ast buffer))
               (eq target-cache (ast target-buffer)))
          (let* ((results (search-results buffer))
                 (i (mod (incf (search-cursor buffer)) (length results))))
            (setf (stack target-buffer)
                  (parse:path-to-stack (aref results i) (ast target-buffer))))
          ;; TODO incremental search (need recursive positional comparison with map-node)
          (let ((results (flex-vector)))
            (loop for i from 0
                  for toplevel-form in (ast target-buffer)
                  do (parse::node-search toplevel-form
                      (first (ast buffer)) () #'parse::node-match
                      (lambda (path)
                        ;; TODO trie conversion
                        (vector-push-extend (cons i (reverse path)) results))))
            (slog results)
            ;; TODO highlight rebased non-hole paths
            (let ((new-cursor (or (position (parse:stack-to-path (stack target-buffer))
                                            results
                                            :test #'equal)
                                  0)))
              ;; TODO emit message that no result was found
              (unless (plusp (length results))
                (setf (focused-buffer ui) buffer)
                (return-from search-forwards t))
              (setf (search-cursor buffer) new-cursor
                    (stack target-buffer)
                    (parse:path-to-stack (aref results new-cursor) (ast target-buffer))
                    (search-results buffer) results
                    (search-ast-cache buffer) (ast buffer)
                    (search-target-ast-cache buffer) (ast target-buffer)))))))
  t)

(setf (gethash (tui-sys:make-event :kind #\s :controlp t) *global-key-handlers*)
      (lambda (view buffer)
        (let ((ui (buffer-ui buffer)))
          (if-let (searchbar
                   (find-if (lambda (b)
                              (typep (buffer-state b) 'search-state))
                            (buffers ui)))
            (search-forwards searchbar)
            (open-search-buffer view buffer)))))

;; (setf (gethash (tui-sys:make-event :kind :right-arrow :controlp t) *default-key-handlers*)
;;       (lambda (view buffer)
;;         (declare (ignore view))
;;         (let* ((stack (stack buffer))
;;                (loc (car stack))
;;                (up (location-node loc))
;;                (ploc (cadr stack))
;;                (upup (location-node ploc)))
;;           (when (and (is-binop-call up)
;;                      (is-binop-call upup)
;;                      (trivia:match (location-id ploc)
;;                        ((list (eql 'body) (eql 0)) t))
;;                      (trivia:match (location-id loc)
;;                        ((list (eql 'body) (eql 1)) t)))
;;             (swap-node (caddr stack)
;;                        (make-instance 'parse:function-call
;;                         :op (op up)
;;                         :body (list (first (body up))
;;                                     (make-instance 'parse:function-call
;;                                      :op (op upup)
;;                                      :body (list (second (body up))
;;                                                  (second (body upup))))))
;;                        buffer)
;;             (descend buffer '(body 1))
;;             (descend buffer '(body 0))))))
;; (setf (gethash (tui-sys:make-event :kind :left-arrow :controlp t) *default-key-handlers*)
;;       (lambda (view buffer)
;;         (declare (ignore view))
;;         (let* ((stack (stack buffer))
;;                (loc (car stack))
;;                (up (location-node loc))
;;                (ploc (cadr (stack buffer)))
;;                (upup (location-node ploc)))
;;           (when (and (is-binop-call up)
;;                      (is-binop-call upup)
;;                      (trivia:match (location-id ploc)
;;                        ((list (eql 'body) (eql 1)) t))
;;                      (trivia:match (location-id loc)
;;                        ((list (eql 'body) (eql 0)) t)))
;;             (swap-node (caddr stack)
;;                        (make-instance 'parse:function-call
;;                         :op (op up)
;;                         :body (list (make-instance 'parse:function-call
;;                                      :op (op upup)
;;                                      :body (list (first (body upup))
;;                                                  (first (body up))))
;;                                     (second (body up))))
;;                        buffer)
;;             (descend buffer '(body 0))
;;             (descend buffer '(body 1))))))
(defun close-focused-buffer (ui)
  "Closes the focused buffer in `ui' and clears related context."
  (when-let (buffer (focused-buffer ui))
    (when (typep (buffer-state buffer) 'debug-state)
      (when-let* ((captured (find 'abort (first (debug-restarts buffer))
                                  :key #'restart-name))
                  (restart (find-restart captured)))
        (invoke-restart-interactively restart))
      (return-from close-focused-buffer))
    ;; careful
    (let* ((remaining (remove buffer (buffers ui)))
           (next (or (cadr (member buffer (buffers ui))) (lastcar remaining))))
      (dolist (candidate (buffers ui))
        (when (typep (buffer-state candidate) 'buffer-state)
          (setf (completion-state candidate) nil)))
      ;; nullify global state
      (when (and (selection ui)
                 (eq (selection-buffer-id (selection ui)) (buffer-id buffer)))
        (setf (selection ui) nil))
      (when (and (pane-drag ui)
                 (eq (pane-drag-buffer-id (pane-drag ui)) (buffer-id buffer)))
        (setf (pane-drag ui) nil))
      ;;
      (setf (buffers ui) remaining (focused-buffer ui) next)
      (unless remaining
        (add-buffer ui :ast (demo-ast) :package *package*)))))

(setf (gethash (tui-sys:make-event :kind #\w :controlp t) *ui-key-handlers*)
      #'close-focused-buffer)

(defun switch-buffer (ui)
  (let ((buffers (buffers ui)))
    (when-let (index (position (focused-buffer ui) buffers))
      (setf (focused-buffer ui) (nth (mod (1+ index) (length buffers)) buffers))))
  t)

;; switch buffer
(setf (gethash (tui-sys:make-event :kind #\o :altp t) *ui-key-handlers*) 'switch-buffer)

(defun save-focused-buffer (ui)
  (when-let (buffer (focused-buffer ui))
    (unless (buffer-source buffer)
      (error "The focused buffer has no source file"))
    (let ((path (weave-serialization:save-file-checked (ast buffer)
                 (buffer-source buffer) #'parse-source)))
      (slog* (list 'saved path)))))

(setf (gethash (tui-sys:make-event :kind #\s :controlp t :altp t) *ui-key-handlers*)
      #'save-focused-buffer)
