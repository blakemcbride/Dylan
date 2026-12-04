;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Inlining.  A call of a generic function that is known to reach one
;;;; small method -- its only method, or the one the classes of the
;;;; arguments choose (calls.lisp) -- is replaced by a copy of the method's
;;;; code, its parameters bound to the arguments; so is a call of a module
;;;; variable that always holds one small function (types.lisp), and a
;;;; call of a closure a let makes of a function with no free variables.
;;;; The C compiler then sees the whole loop that iterates over a range or
;;;; a stretchy vector, not calls into the library, and the copy's types
;;;; follow from the caller's: a test of an argument already known to be an
;;;; integer is dropped, and so on.
;;;;
;;;; A call that passes a known function -- a closure, a function's or a
;;;; generic function's variable -- may copy a larger function
;;;; (*SPECIALIZE-SIZE*): the copy is the library's function specialized
;;;; for the program, its calls of that argument direct or inlined in their
;;;; turn.  So sort with a test: given, say, runs its merge loop with the
;;;; test inline.
;;;;
;;;; Only the program's functions are inlined into, never the library's,
;;;; whose C must not depend on the program.  A function qualifies if it is
;;;; small enough (*INLINE-SIZE*), binds no exits and has no cleanups,
;;;; calls no next method, takes no #rest, and uses no variable of an
;;;; enclosing function -- and, if not a method, specializes none of its
;;;; parameters, which it would check.  The loops and closures it makes are
;;;; copied too.  The calls in a copy may be inlined in their turn, after
;;;; the types are found again, to a depth of *INLINE-DEPTH*, but a
;;;; function is never inlined into a copy of itself.
;;;;
;;;; Nothing the program can see changes: the method run is the one
;;;; dispatch would run, with the same arguments, and its keyword
;;;; arguments' defaults are evaluated as its entry would.

(in-package #:dylan-compiler)

(defparameter *inline-size* 16
  "The most calls, primitives, ifs and assignments a function's code may
have to be inlined.")

(defparameter *specialize-size* 80
  "The size limit when the call passes a known function.")

(defparameter *costly-copies* 32
  "How many copies a program may hold of one function whose copy is costly:
one that makes functions (closures), each of which is a C function of its
own in every copy, or one too large to be inlined but for a known function
passed to it.  Without a limit a helper with a handler-case, called at
thousands of places, made C that took minutes and gigabytes to compile
(Bugs11 C5).")

(defvar *costly-copies-made* nil
  "IR-FN -> how many costly copies of it were made; :MAKES-FUNCTIONS and
the IR-FN -> whether its code makes functions.")

(defun makes-functions-p (fn)
  "Does FN's code make a function (not a local one of a letrec, whose
calls are jumps)?"
  (let ((key (cons :makes-functions fn)))
    (multiple-value-bind (known found) (gethash key *costly-copies-made*)
      (if found
          known
          (setf (gethash key *costly-copies-made*)
                (labels ((walk-fn (f)
                           (or (and (listp (ir-fn-keys f))
                                    (some (lambda (k) (walk (ir-key-default k))) (ir-fn-keys f)))
                               (walk (ir-fn-body f))))
                         (walk (e)
                           (typecase e
                             (ir-lambda t)
                             (ir-let (or (walk (ir-let-value e)) (walk (ir-let-body e))))
                             (ir-mv-let (or (walk (ir-mv-let-value e)) (walk (ir-mv-let-body e))))
                             (ir-seq (some #'walk (ir-seq-forms e)))
                             (ir-if (or (walk (ir-if-then e)) (walk (ir-if-else e))))
                             (ir-set (walk (ir-set-value e)))
                             (ir-global-set (walk (ir-global-set-value e)))
                             (ir-letrec (or (some #'walk-fn (ir-letrec-fns e))
                                            (walk (ir-letrec-body e)))))))
                  (walk-fn fn)))))))

(defun costly-copy-p (fn size)
  "Is a copy of FN, of SIZE, one that *COSTLY-COPIES* limits?"
  (or (and (integerp size) (> size *inline-size*))
      (makes-functions-p fn)))

(defparameter *inline-depth* 3
  "How many times a copy's calls may be inlined in their turn.")

(defvar *inline-chains* nil
  "IR-CALL -> the methods whose inlining made it, innermost first.")

(defun inline-calls (ir)
  "Inline the calls of the program's functions that qualify, finding the
types again before each round; leave IR analyzed afresh."
  (let ((*ivar-counter* (reduce #'max (ir-bound-vars ir) :key #'ivar-id :initial-value 0))
        (*fn-counter* (reduce #'max (ir-fns ir) :key #'ir-fn-id :initial-value 0))
        (*inline-chains* (make-hash-table :test #'eq))
        (*costly-copies-made* (make-hash-table :test #'equal))
        (bodies (make-hash-table :test #'eq)))  ; fn -> T if it qualifies
    (loop repeat (1+ *inline-depth*)
          do (let ((fns (ir-fns ir)) (changed nil))
               (infer-types fns)
               (dolist (fn fns)
                 (unless (ir-fn-library-p fn)
                   (when (inline-in-fn fn bodies) (setf changed t))))
               (unless changed (return))
               (reanalyze-program ir)
               (note-let-values ir)))))

(defun note-let-values (ir)
  "Record the value of every let in IR (*LET-VALUES*)."
  (dolist (fn (ir-fns ir))
    (labels ((walk (e)
               (typecase e
                 (ir-let (setf (gethash (ir-let-var e) *let-values*) (ir-let-value e))
                         (walk (ir-let-value e)) (walk (ir-let-body e)))
                 (ir-mv-let (walk (ir-mv-let-value e)) (walk (ir-mv-let-body e)))
                 (ir-seq (mapc #'walk (ir-seq-forms e)))
                 (ir-if (walk (ir-if-then e)) (walk (ir-if-else e)))
                 (ir-letrec (walk (ir-letrec-body e)))
                 (ir-bind-exit (walk (ir-bind-exit-body e)))
                 (ir-unwind (walk (ir-unwind-protected e)) (walk (ir-unwind-cleanup e))))))
      (when (listp (ir-fn-keys fn))
        (dolist (k (ir-fn-keys fn)) (walk (ir-key-default k))))
      (walk (ir-fn-body fn)))))

(defun toplevel-order (ir)
  "Each top-level IR-FN -> its place in the program; and each definition
node that surely runs when its top-level form does, and the module
variable it defines, -> the place of that form.  A definition in an arm
of an if, or within a bind-exit, an unwind-protect or a local function,
may not run (chapter 6: a definition takes effect when it runs), so
neither it nor its variable is noted for it."
  (let ((order (make-hash-table :test #'eq)))
    (loop for top in (ir-program-toplevels ir)
          for i from 0
          do (setf (gethash top order) i)
             (labels ((note (var)
                        (when (and var (not (gethash var order)))
                          (setf (gethash var order) i)))
                      (note-slot (slot)
                        (note (slot-spec-getter slot))
                        (note (slot-spec-setter slot)))
                      (walk (e)
                        ;; Only what surely runs once the code before it
                        ;; has: nothing in a top-level form can leave it
                        ;; early but an exit to a bind-exit within it,
                        ;; whose body is not walked, or an error, which
                        ;; ends the program.
                        (typecase e
                          (ir-define-variable (note (ir-define-variable-var e)))
                          ;; A class's and a generic function's variable has
                          ;; its value once its definition runs (chapter 6)
                          (ir-define-class (setf (gethash e order) i)
                                           (note (ir-define-class-var e))
                                           (mapc #'note-slot (ir-define-class-slots e)))
                          (ir-define-slot (setf (gethash e order) i)
                                          (note-slot (ir-define-slot-slot e)))
                          (ir-define-generic (setf (gethash e order) i)
                                             (note (ir-define-generic-var e)))
                          (ir-define-method (setf (gethash e order) i)
                                            (note (ir-define-method-var e)))
                          (ir-let (walk (ir-let-value e)) (walk (ir-let-body e)))
                          (ir-mv-let (walk (ir-mv-let-value e)) (walk (ir-mv-let-body e)))
                          (ir-seq (mapc #'walk (ir-seq-forms e))))))
               (walk (ir-fn-body top))))
    order))

(defun defined-before-p (var fn)
  "Is the module variable VAR defined by a top-level form before the one
FN's code is in?  Then FN's code runs only once VAR has its value: the
top-level forms run in order, and FN is made by its own -- a method too,
which is attached only when its define-method runs (chapter 6)."
  (let ((defined (gethash var *toplevel-order*))
        (here (gethash (fn-toplevel fn) *toplevel-order*)))
    (and defined here (< defined here))))

(defun within-method-of-p (fn var)
  "Is FN's code that of a method of the generic function VAR, or within
one?  Then VAR has its value: the method is attached."
  (loop for f = fn then (ir-fn-parent f)
        while f
        thereis (let ((m (gethash f *method-of-fn*)))
                  (and m (eq (gmethod-var m) var)))))

(defun known-bound-p (var fn)
  "Does the module variable VAR surely have a value when FN's code reads
it: the library's, defined before, or the generic function a method of
which FN's code is in?"
  (or (eq (module-var-module var) (dylan-module))
      (defined-before-p var fn)
      (and (gethash var *gfuns*) (within-method-of-p fn var))))

;;; Which methods qualify

(defun code-size (fn)
  "How many calls, primitives, ifs and assignments FN's code has, with the
functions it makes; or NIL if it binds an exit, has a cleanup, or defines
anything."
  (let ((count 0))
    (labels ((walk-fn (f)
               (when (listp (ir-fn-keys f))
                 (dolist (k (ir-fn-keys f)) (walk (ir-key-default k))))
               (walk (ir-fn-body f)))
             (walk (e)
               (when (typep e '(or ir-call ir-prim ir-if ir-set ir-global-set))
                 (incf count))
               (etypecase e
                 ((or const ivar ir-global-ref))
                 (ir-let (walk (ir-let-value e)) (walk (ir-let-body e)))
                 (ir-mv-let (walk (ir-mv-let-value e)) (walk (ir-mv-let-body e)))
                 (ir-seq (mapc #'walk (ir-seq-forms e)))
                 (ir-if (walk (ir-if-then e)) (walk (ir-if-else e)))
                 ((or ir-call ir-prim ir-global-set ir-set))
                 (ir-letrec (mapc #'walk-fn (ir-letrec-fns e)) (walk (ir-letrec-body e)))
                 (ir-lambda (walk-fn (ir-lambda-fn e)))
                 ((or ir-bind-exit ir-unwind
                      ir-define-variable ir-define-generic ir-define-method
                      ir-define-class ir-define-class-start ir-define-slot)
                  (return-from code-size nil)))))
      (walk-fn fn)
      count)))

(defun inlinable-fn-p (fn bodies limit)
  "Does FN qualify for inlining, its code no larger than LIMIT?"
  (let ((size (multiple-value-bind (known found) (gethash fn bodies)
                (if found
                    known
                    (setf (gethash fn bodies)
                          (and (member (ir-fn-kind fn) '(:method :lambda))
                               ;; A function, not a method, checks its
                               ;; specializers.
                               (or (eq (ir-fn-kind fn) :method)
                                   (every #'null (ir-fn-specializers fn)))
                               (null (ir-fn-rest fn))
                               (not (uses-next-method-p fn))
                               (null (ir-fn-free-vars fn))
                               (not (refers-to-assigned-library-var-p fn))
                               (code-size fn)))))))
    (and size (<= size limit))))

(defun refers-to-assigned-library-var-p (fn)
  "Is FN the library's, and does its code, or a function it makes, refer
to a library variable the program assigns?  The library's own C keeps
the library's functions whatever the program stores in their variables
(VARIABLE-GLOBAL-P); a copy of the code in the program's would read the
variable instead, so the library's code must be called, not copied."
  (and (ir-fn-library-p fn)
       (labels ((assigned-p (a)
                  (and (ir-global-ref-p a)
                       (not (ir-global-ref-library a))
                       (library-var-p (ir-global-ref-var a))
                       (gethash (ir-global-ref-var a) *assigned-globals*)))
                (walk-fn (f)
                  (or (and (listp (ir-fn-keys f))
                           (some (lambda (k) (walk (ir-key-default k))) (ir-fn-keys f)))
                      (walk (ir-fn-body f))))
                (walk (e)
                  (typecase e
                    (ir-global-ref (assigned-p e))
                    (ir-call (or (assigned-p (ir-call-function e))
                                 (some #'assigned-p (ir-call-arguments e))))
                    (ir-prim (some #'assigned-p (ir-prim-arguments e)))
                    (ir-global-set (walk (ir-global-set-value e)))
                    (ir-set (walk (ir-set-value e)))
                    (ir-let (or (walk (ir-let-value e)) (walk (ir-let-body e))))
                    (ir-mv-let (or (walk (ir-mv-let-value e)) (walk (ir-mv-let-body e))))
                    (ir-seq (some #'walk (ir-seq-forms e)))
                    (ir-if (or (walk (ir-if-test e)) (walk (ir-if-then e)) (walk (ir-if-else e))))
                    (ir-letrec (or (some #'walk-fn (ir-letrec-fns e)) (walk (ir-letrec-body e))))
                    (ir-lambda (walk-fn (ir-lambda-fn e)))
                    (ir-bind-exit (walk (ir-bind-exit-body e)))
                    (ir-unwind (or (walk (ir-unwind-protected e)) (walk (ir-unwind-cleanup e)))))))
         (walk-fn fn))))

(defun known-function-atom-p (a)
  "Is A known when compiling to be a particular function: a closure made
of a function with no free variables, a module variable that always holds
one function, or a generic function?"
  (and (ivar-p a)
       (or (let ((v (and (not (ivar-assigned-p a)) (gethash a *let-values*))))
             (and (ir-lambda-p v) (null (ir-fn-free-vars (ir-lambda-fn v)))))
           (let ((v (static-value a)))
             (and (eq (car v) :global)
                  (or (gethash (second v) *gfuns*)
                      (gethash (second v) *global-functions*)))))))

(defun size-limit (args fn)
  "How large a function a call of FN on ARGS may inline: larger if one of
ARGS is a known function, which the copy may then call directly or inline;
once FN has *COSTLY-COPIES* costly copies, no larger for that, and none at
all if it makes functions."
  (cond ((< (gethash fn *costly-copies-made* 0) *costly-copies*)
         (if (some #'known-function-atom-p args) *specialize-size* *inline-size*))
        ((makes-functions-p fn) -1)
        (t *inline-size*)))

(defun inline-allowed-p (e fn)
  "May the call E, made by inlining the fns of its chain, inline FN?"
  (let ((chain (gethash e *inline-chains*)))
    (and (not (member fn chain))
         (< (length chain) *inline-depth*))))

(defun inline-target (e bodies caller)
  "The fn the call E in CALLER's code can be replaced by, and its arguments
in order."
  (declare (ignorable caller))
  (let ((global (or (global-callee e)
                    ;; A closure made by a let, not a local function of a
                    ;; letrec, whose calls are jumps (contify.lisp)
                    (let* ((f (ir-call-function e))
                           (v (and (ivar-p f) (not (ivar-assigned-p f))
                                   (gethash f *let-values*))))
                      (and (ir-lambda-p v) (ir-lambda-fn v))))))
    (when global
      (return-from inline-target
        (and (eq (ir-fn-kind global) :lambda)
             (= (length (ir-call-arguments e)) (length (ir-fn-required global)))
             (null (ir-fn-keys global))
             (inlinable-fn-p global bodies (size-limit (ir-call-arguments e) global))
             (inline-allowed-p e global)
             (values global (ir-call-arguments e))))))
  (multiple-value-bind (kind g swap own) (call-callee e)
    ;; Not the library's own arithmetic, which a program's method must not
    ;; replace.
    (when (and (eq kind :generic) (not own))
      (let* ((args (if swap (reverse (ir-call-arguments e)) (ir-call-arguments e)))
             (n (length args))
             (m (and (not (resolved-make-class g args))
                     (not (and (<= 1 n 2)
                               (instance-slot-number g (if (= n 1) :getter :setter))))
                     (null (inline-cases g args))
                     (or (let ((sole (sole-method g)))
                           (and sole (= n (gfun-required g))
                                (method-certain-p sole caller)
                                sole))
                         (resolved-method g args nil caller))))
             (fn (and m (eq (gmethod-kind m) :ir) (gmethod-fn m))))
        (when (and fn
                   (inlinable-fn-p fn bodies (size-limit args fn))
                   (inline-allowed-p e fn))
          (values fn args))))))

;;; Replacing calls

(defun inline-in-fn (fn bodies)
  "Inline the calls in FN's code that qualify; answer whether any was."
  (let ((changed nil))
    (labels ((expr (e)
               ;; E with its calls replaced
               (typecase e
                 (ir-call (multiple-value-bind (callee args) (inline-target e bodies fn)
                            (if callee
                                (progn (setf changed t)
                                       (when (costly-copy-p callee (gethash callee bodies))
                                         (incf (gethash callee *costly-copies-made* 0)))
                                       (inline-copy e callee args fn))
                                e)))
                 (ir-let
                  (let ((value (expr (ir-let-value e)))
                        (body (expr (ir-let-body e))))
                    (splice value (lambda (v) (relocate (make-ir-let (ir-let-var e) v body) e)))))
                 (ir-mv-let
                  (let ((value (expr (ir-mv-let-value e)))
                        (body (expr (ir-mv-let-body e))))
                    (splice value (lambda (v)
                                    (relocate (make-ir-mv-let (ir-mv-let-vars e) (ir-mv-let-rest e)
                                                              v body)
                                              e)))))
                 (ir-seq (relocate (make-ir-seq (mapcar #'expr (ir-seq-forms e))) e))
                 (ir-if
                  (multiple-value-bind (then else) (if-refinements e)
                    (setf (ir-if-then e) (with-refinements (then) (expr (ir-if-then e)))
                          (ir-if-else e) (with-refinements (else) (expr (ir-if-else e)))))
                  e)
                 (ir-letrec (setf (ir-letrec-body e) (expr (ir-letrec-body e))) e)
                 (ir-bind-exit (setf (ir-bind-exit-body e) (expr (ir-bind-exit-body e))) e)
                 (ir-unwind (setf (ir-unwind-protected e) (expr (ir-unwind-protected e))
                                  (ir-unwind-cleanup e) (expr (ir-unwind-cleanup e)))
                            e)
                 (t e))))
      (let ((*refinements* '()))
        (when (listp (ir-fn-keys fn))
          (dolist (k (ir-fn-keys fn))
            (setf (ir-key-default k) (expr (ir-key-default k)))))
        (setf (ir-fn-body fn) (expr (ir-fn-body fn)))))
    changed))

(defun relocate (new old)
  (when (ir-node-p new)
    (setf (ir-node-location new) (ir-node-location old)))
  new)

(defun splice (e k)
  "An expression evaluating E, then (K value): the bindings and effects of
E moved out, so that the value K is given is not a let, mv-let or
sequence, as the IR wants a let's value to be."
  (typecase e
    (ir-let (setf (ir-let-body e) (splice (ir-let-body e) k)) e)
    (ir-mv-let (setf (ir-mv-let-body e) (splice (ir-mv-let-body e) k)) e)
    (ir-seq (let ((forms (ir-seq-forms e)))
              (make-ir-seq (append (butlast forms)
                                   (list (splice (car (last forms)) k))))))
    (t (funcall k e))))

(defun inline-copy (call fn args caller)
  "The code of FN, a method, on ARGS -- what the call CALL in CALLER's code
does."
  (let* ((map (make-hash-table :test #'eq))
         (chain (cons fn (gethash call *inline-chains*)))
         (binder caller)                ; the fn whose code is being copied into
         (bindings '()))                ; (var . expression), in order
    (labels ((fresh (var)
               (let ((new (make-ivar (ivar-name var)
                                     (if (and (eq binder caller)
                                              (member (ivar-kind var) '(:param :key)))
                                         :let
                                         (ivar-kind var))
                                     binder)))
                 (setf (ivar-assigned-p new) (ivar-assigned-p var)
                       (gethash var map) new)
                 (let ((declared (ivar-declared-type var)))
                   (when declared
                     (setf (ivar-declared-type new) (gethash declared map declared))))
                 new))
             (atom* (a) (if (ivar-p a) (gethash a map a) a))
             (copy-fn (f)
               ;; A function made in the code copied, made anew within BINDER
               (let ((new (%make-ir-fn (incf *fn-counter*) (ir-fn-kind f) (ir-fn-name f)
                                       binder (ir-fn-location f)))
                     (outer binder))
                 (setf (ir-fn-specializers new) (mapcar (lambda (s) (and s (atom* s)))
                                                        (ir-fn-specializers f)))
                 (setf binder new)
                 (unwind-protect
                      (progn
                        (setf (ir-fn-required new) (mapcar #'fresh (ir-fn-required f))
                              (ir-fn-next new) (and (ir-fn-next f) (fresh (ir-fn-next f)))
                              (ir-fn-rest new) (and (ir-fn-rest f) (fresh (ir-fn-rest f)))
                              (ir-fn-keys new)
                              (if (listp (ir-fn-keys f))
                                  (mapcar (lambda (k)
                                            (let ((default (copy (ir-key-default k))))
                                              (make-ir-key (ir-key-keyword k)
                                                           (fresh (ir-key-var k))
                                                           default)))
                                          (ir-fn-keys f))
                                  (ir-fn-keys f))
                              (ir-fn-body new) (copy (ir-fn-body f))))
                   (setf binder outer))
                 new))
             (copy (e)
               (with-location ((if (ir-node-p e) (ir-node-location e) *location*))
                 (etypecase e
                   (const e)
                   (ivar (atom* e))
                   (ir-let (let* ((value (copy (ir-let-value e)))
                                  (var (fresh (ir-let-var e))))
                             (make-ir-let var value (copy (ir-let-body e)))))
                   (ir-mv-let (let* ((value (copy (ir-mv-let-value e)))
                                     (vars (mapcar #'fresh (ir-mv-let-vars e)))
                                     (rest (and (ir-mv-let-rest e) (fresh (ir-mv-let-rest e)))))
                                (make-ir-mv-let vars rest value (copy (ir-mv-let-body e)))))
                   (ir-seq (make-ir-seq (mapcar #'copy (ir-seq-forms e))))
                   (ir-if (make-ir-if (atom* (ir-if-test e)) (copy (ir-if-then e))
                                      (copy (ir-if-else e))))
                   (ir-call (let ((new (make-ir-call (atom* (ir-call-function e))
                                                     (mapcar #'atom* (ir-call-arguments e)))))
                              (setf (gethash new *inline-chains*) chain
                                    (ir-call-site new) binder
                                    (ir-call-own new) (if (own-arithmetic-call-p e) :yes :no))
                              new))
                   (ir-prim (make-ir-prim (ir-prim-name e) (mapcar #'atom* (ir-prim-arguments e))))
                   (ir-global-ref (let ((ref (make-ir-global-ref (ir-global-ref-var e))))
                                    (setf (ir-global-ref-library ref) (ir-global-ref-library e))
                                    ref))
                   (ir-global-set (make-ir-global-set (ir-global-set-var e)
                                                      (atom* (ir-global-set-value e))))
                   (ir-set (make-ir-set (atom* (ir-set-var e)) (atom* (ir-set-value e))))
                   (ir-letrec (let ((vars (mapcar #'fresh (ir-letrec-vars e))))
                                (make-ir-letrec vars (mapcar #'copy-fn (ir-letrec-fns e))
                                                (copy (ir-letrec-body e)))))
                   (ir-lambda (make-ir-lambda (copy-fn (ir-lambda-fn e))))))))
      ;; The required parameters: an argument in place of a parameter,
      ;; where neither is ever assigned, else a variable bound to it
      (loop for var in (ir-fn-required fn)
            for a in args
            do (if (or (ivar-assigned-p var) (and (ivar-p a) (ivar-assigned-p a)))
                   (push (cons (fresh var) a) bindings)
                   (setf (gethash var map) a)))
      (when (ir-fn-next fn)
        (setf (gethash (ir-fn-next fn) map) (make-const dylan::dylan%false)))
      ;; The keyword parameters: the leftmost value given, else the default.
      ;; A value given is an atom of the caller's code, as the required
      ;; arguments are, never mapped: when FN calls itself, the map
      ;; already holds FN's own parameters, and an argument that names one
      ;; of them means the caller's value, not the copy's.
      (when (listp (ir-fn-keys fn))
        (let ((pairs (nthcdr (length (ir-fn-required fn)) args)))
          (dolist (k (ir-fn-keys fn))
            (let ((given (loop for (key value) on pairs by #'cddr
                               when (eql (const-value (constant-atom* key)) (ir-key-keyword k))
                                 return value)))
              (let ((value (if given given (copy (ir-key-default k)))))
                (push (cons (fresh (ir-key-var k)) value) bindings))))))
      (let ((body (copy (ir-fn-body fn))))
        (labels ((bind (bindings)
                   (if (null bindings)
                       body
                       (destructuring-bind ((var . value) . more) bindings
                         (splice value (lambda (v)
                                         (let ((*location* (ir-node-location call)))
                                           (make-ir-let var v (bind more)))))))))
          (bind (reverse bindings)))))))
