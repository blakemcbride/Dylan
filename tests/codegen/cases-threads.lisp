;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Test programs for threads (Phase 7, an extension), in the form of
;;;; cases.lisp.  Threads run in any order, so the programs print only what
;;;; does not depend on it.  Each thread has a 256 KB stack too (glibc gives
;;;; threads the stack limit's size).

(
 ;; join-thread answers the function's values; current-thread.
 (thread-values
  "(define t1 (make-thread (method () (values 1 2))))
   (bind ((a b (join-thread t1))) (print (list a b)))
   (print (join-thread t1))
   (define t2 (make-thread (method () (current-thread))))
   (print (list (id? (join-thread t2) t2) (id? (current-thread) t2)))
   (print (instance? t2 <thread>))"
  "(1 2)
1
(#t #f)
#t
"
  :compiler-only t)

 ;; Eight threads add to one counter: under a lock, and atomically.
 (locks-and-atomics
  "(define spawn (method (n f) (for ((i 0 (+ i 1)) (l '() (cons (make-thread f) l))) ((= i n) l))))
   (define join-all (method (l) (unless (id? l '()) (join-thread (car l)) (join-all (cdr l)))))
   (define counter 0)
   (define lock (make <lock>))
   (join-all (spawn 8 (method () (dotimes (i 10000) (with-lock (lock) (set! counter (+ counter 1)))))))
   (print counter)
   (define atomic (make <atomic-integer>))
   (join-all (spawn 8 (method () (dotimes (i 10000) (atomic-add! atomic 1)))))
   (print (atomic-value atomic))
   (print (list (atomic-compare-and-swap! atomic 80000 5) (atomic-compare-and-swap! atomic 80000 6)
                (atomic-value atomic)))
   (define r (make <recursive-lock>))
   (print (with-lock (r) (with-lock (r) 'twice)))"
  "80000
80000
(#t #f 5)
twice
"
  :compiler-only t)

 ;; A producer and a consumer, with a condition variable.
 (condition-variable
  "(define lock (make <lock>))
   (define ready (make <condition-variable>))
   (define queue '())
   (define consumer
     (make-thread
       (method ()
         (bind-methods ((take (sum count)
                          (if (= count 100)
                              sum
                              (bind ((item (with-lock (lock)
                                             (while (id? queue '())
                                               (wait-condition-variable ready lock))
                                             (bind ((x (car queue))) (set! queue (cdr queue)) x))))
                                (take (+ sum item) (+ count 1))))))
           (take 0 0)))))
   (dotimes (i 100)
     (with-lock (lock) (set! queue (cons (+ i 1) queue)) (notify-condition-variable ready)))
   (print (join-thread consumer))"
  "5050
"
  :compiler-only t)

 ;; Each thread has its own value of a thread variable.
 (thread-variables
  "(define-thread-variable *depth* 0)
   (print (join-thread (make-thread (method () (set! *depth* 9) *depth*))))
   (print *depth*)
   (print (dynamic-bind ((*depth* 5)) *depth*))
   (print *depth*)
   (print (join-thread (make-thread (method () (dynamic-bind ((*depth* 7)) (+ *depth* 1))))))
   (print (bind-exit (out) (dynamic-bind ((*depth* 3)) (out *depth*))))
   (print *depth*)"
  "9
0
5
0
8
3
0
"
  :compiler-only t)

 ;; A serious condition a thread does not handle ends that thread, and
 ;; join-thread signals a <thread-error> holding it.
 (unhandled-in-thread
  "(define t1 (make-thread (method () (error \"boom ~a\" 1))))
   (print (handler-case (join-thread t1)
            ((<thread-error> condition: c)
             (condition-format-arguments (thread-error-condition c)))))
   (print (join-thread (make-thread (method () (handler-case (car 5) ((<error>) 'handled))))))
   (print 'alive)
   (join-thread (make-thread (method () (error \"again\"))))"
  "(1)
handled
alive
"
  :error "a thread ended with an unhandled condition: again"
  :compiler-only t)

 ;; Threads allocating at once, with the collector running.
 (allocation
  "(define sum-list (method (l s) (if (id? l '()) s (sum-list (cdr l) (+ s (car (car l)))))))
   (define work (method () (bind ((l (for ((i 0 (+ i 1)) (l '() (cons (list i) l))) ((= i 200000) l))))
                             (sum-list l 0))))
   (define ts (for ((i 0 (+ i 1)) (l '() (cons (make-thread work) l))) ((= i 6) l)))
   (bind-methods ((all (l) (unless (id? l '()) (print (join-thread (car l))) (all (cdr l)))))
     (all ts))"
  "19999900000
19999900000
19999900000
19999900000
19999900000
19999900000
"
  :compiler-only t)

 ;; A million tail calls on a thread's own stack.
 (thread-tail-calls
  "(define loop (method (n) (if (= n 0) 'done (loop (- n 1)))))
   (print (join-thread (make-thread (method () (loop 1000000)))))"
  "done
"
  :compiler-only t)

 ;; Threads whose <thread> the program drops at once, while it allocates:
 ;; a collection before a thread has started must not free it (in
 ;; gc-stress mode this crashed about one run in three).
 (dropped-threads
  "(define counter (make <atomic-integer>))
   (define-method spawn (i)
     (bind ((data (list i (* i 2) (vector i \"x\"))))
       (make-thread (method () (when (= (car data) i) (atomic-add! counter 1))))
       #f))
   (dotimes (i 3000) (spawn i) (size (make <vector> size: 50)))
   (for ((n 0 (+ n 1))) ((or (= (atomic-value counter) 3000) (> n 10000000)))
     (thread-yield))
   (print (atomic-value counter))"
  "3000
"
  :compiler-only t)

 (lock-not-held
  "(define l (make <lock>)) (print (handler-case (release-lock l) ((<error>) 'caught))) (acquire-lock l) (acquire-lock l)"
  "caught
"
  :error "holds the lock already"
  :compiler-only t)
 ;; A lock held by a thread that has ended is not held by a thread made
 ;; after it, which may have the same pthread_t (Bugs08 C19)
 (lock-held-by-an-ended-thread
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define l (make <lock>))
(join-thread (make-thread (method () (acquire-lock l) 'held-and-gone)))
(dotimes (i 5)
  (print (join-thread (make-thread (method () (try (method () (release-lock l) 'released)))))))
(define r (make <recursive-lock>))
(join-thread (make-thread (method () (acquire-lock r) (acquire-lock r) 'held)))
(print (join-thread (make-thread (method () (try (method () (release-lock r) 'released))))))
(define cv (make <condition-variable>))
(print (join-thread (make-thread (method () (try (method () (wait-condition-variable cv l)))))))"
  "\"ERR: release-lock: the thread does not hold the lock: {instance of <lock>}\"
\"ERR: release-lock: the thread does not hold the lock: {instance of <lock>}\"
\"ERR: release-lock: the thread does not hold the lock: {instance of <lock>}\"
\"ERR: release-lock: the thread does not hold the lock: {instance of <lock>}\"
\"ERR: release-lock: the thread does not hold the lock: {instance of <lock>}\"
\"ERR: release-lock: the thread does not hold the lock: {instance of <recursive-lock>}\"
\"ERR: wait-condition-variable: the thread does not hold the lock: {instance of <lock>}\"
"
  :compiler-only t)
 ;; Threads that run define-methods at once: each method is attached
 ;; once, the last made.
 (define-method-in-threads
  "(define mg (make <generic-function> required: 1))
(define-method defs-int (n) (define-method mg ((x <integer>)) (list 'int n)))
(define-method defs-str (n) (define-method mg ((x <string>)) (list 'str n)))
(define-method defs-sym (n) (define-method mg ((x <symbol>)) (list 'sym n)))
(define-method loop-it (f) (method () (for ((i 0 (+ i 1))) ((= i 20000) 'ok) (f i))))
(define t1 (make-thread (loop-it defs-int)))
(define t2 (make-thread (loop-it defs-str)))
(define t3 (make-thread (loop-it defs-sym)))
(join-thread t1) (join-thread t2) (join-thread t3)
(print (list (mg 1) (mg \"a\") (mg 'a) (size (generic-function-methods mg))))
(define-method sg ((x <character>)) 'char)
(define-method sdefs-int (n) (define-method sg ((x <integer>)) (list 'int n)))
(define-method sdefs-str (n) (define-method sg ((x <string>)) (list 'str n)))
(define t4 (make-thread (loop-it sdefs-int)))
(define t5 (make-thread (loop-it sdefs-str)))
(join-thread t4) (join-thread t5)
(print (list (sg 1) (sg \"a\") (sg #\\a) (size (generic-function-methods sg))))"
  "((int 19999) (str 19999) (sym 19999) 3)
((int 19999) (str 19999) char 3)
"
  :compiler-only t)
 ;; Threads that run define-slots on one class at once: no slot is lost,
 ;; in the class or its subclass (Bugs07 C13).
 (define-slot-in-threads
  "(define-class <a> (<object>))
(define-class <b> (<a>))
(define-macro slots (p n)
  (bind ((l '()))
    (for ((i n (- i 1))) ((= i 0))
      (set! l (add l (list 'define-slot '<a> (as <symbol> (format #f \"s~a-~a\" p i)) init-value: i))))
    (concatenate (list 'begin) l)))
(define-macro getters (p n)
  (bind ((l '()))
    (for ((i n (- i 1))) ((= i 0))
      (set! l (add l (as <symbol> (format #f \"s~a-~a\" p i)))))
    (concatenate (list 'list) l)))
(define go (make <atomic-integer>))
(define-method defs1 () (atomic-add! go 1) (until (= (atomic-value go) 2)) (slots 1 100) 'one)
(define-method defs2 () (atomic-add! go 1) (until (= (atomic-value go) 2)) (slots 2 100) 'two)
(define t1 (make-thread defs1))
(define t2 (make-thread defs2))
(print (list (join-thread t1) (join-thread t2)))
(define x (make <b>))
(print (list (size (slot-descriptors <a>)) (size (slot-descriptors <b>))
             (reduce + 0 (map (method (g) (g x)) (concatenate (getters 1 100) (getters 2 100))))))"
  "(one two)
(200 200 10100)
"
  :compiler-only t)
 ;; A define-method run while another thread calls its generic function,
 ;; one made by make or a define-method's: the call sees the methods
 ;; whole, before or after (Bugs07 C14; with --sanitize thread, no race).
 (define-method-while-called
  "(define g (make <generic-function> debug-name: 'g required: 1))
(define-method add-int () (define-method g ((x <integer>)) (* x 2)))
(define-method add-str () (define-method g ((x <string>)) (size x)))
(add-int)
(define caller (make-thread (method () (dotimes (i 200000) (g i)) 'called)))
(define adder (make-thread (method () (dotimes (i 2000) (add-int) (add-str)) 'added)))
(print (list (join-thread caller) (join-thread adder)))
(define-method sg ((x <character>)) 'char)
(define-method sdefs-int (n) (define-method sg ((x <integer>)) (list 'int n)))
(define-method sdefs-str (n) (define-method sg ((x <string>)) (list 'str n)))
(define-method sdefs-clo (n) (define-method sg ((x <symbol>)) (list 'sym n)))
(sdefs-int -1) (sdefs-str -1) (sdefs-clo -1)
(define caller2 (make-thread (method () (dotimes (i 200000) (sg 1) (sg #\\a) (sg 'a)) 'called)))
(define adder2 (make-thread (method () (dotimes (i 2000) (sdefs-int i) (sdefs-str i) (sdefs-clo i)) 'added)))
(print (list (join-thread caller2) (join-thread adder2) (sg 1) (sg 'a)))"
  "(called added)
(called added (int 1999) (sym 1999))
"
  :compiler-only t)
 ;; An instance copied in another thread while a define-slot gives its
 ;; class a slot: a copy made before the instance has the slot's value is
 ;; given it as well (Bugs08 C26; with --sanitize thread, no race).
 (copy-while-define-slot
  "(define-class <pc> (<object>) (pa init-keyword: pa:))
(define first-one (make <pc> pa: 0))
(define copies '())
(define l (make <lock>))
(define-method copier ()
  (dotimes (i 20000)
    (bind ((c (shallow-copy first-one)))
      (with-lock (l) (set! copies (cons c copies)))))
  'done)
(define t (make-thread copier))
(define-method started? () (with-lock (l) (not (empty? copies))))
(for () ((started?)))
(define-slot <pc> pb init-function: (method () (dotimes (i 20000) i) (list 2)))
(print (join-thread t))
(print (size copies))
(print (every? (method (c) (slot-initialized? c pb)) copies))
(print (pb (first copies)))"
  "done
20000
#t
(2)
"
  :compiler-only t)
 ;; A thread whose unhandled error a cleanup's exit cuts short runs on, and
 ;; join-thread answers its result; a later unhandled error ends it
 ;; (Bugs10 C9).
 (unhandled-error-cut-short-by-a-cleanup
  "(define t
  (make-thread
    (method ()
      (format #t \"result: ~s~%\"
              (bind-exit (k)
                (unwind-protect (error \"boom ~a\" 1)
                  (format #t \"cleanup runs~%\")
                  (k 'cleanup-exit))))
      (format #t \"thread still running~%\")
      42)))
(format #t \"join: ~s~%\"
        (handler-case (join-thread t)
          ((<thread-error> condition: e) (list 'thread-error (thread-error-condition e)))))
(define t2
  (make-thread
    (method ()
      (bind-exit (k)
        (unwind-protect (error \"first ~a\" 1)
          (k 'cleanup-exit)))
      (error \"second ~a\" 2))))
(format #t \"join2: ~s~%\"
        (handler-case (join-thread t2)
          ((<thread-error> condition: e) (list 'thread-error (thread-error-condition e)))))
(define t3 (make-thread (method () (error \"plain ~a\" 3))))
(format #t \"join3: ~s~%\"
        (handler-case (join-thread t3)
          ((<thread-error> condition: e) (list 'thread-error (thread-error-condition e)))))"
  "cleanup runs
result: cleanup-exit
thread still running
join: 42
join2: (thread-error second 2)
join3: (thread-error plain 3)
"
  :compiler-only t)
 ;; An exit procedure or a next-handler of a thread that has ended is
 ;; refused in a later thread, which usually has the dead thread's stack
 ;; and so frames at the same addresses and depths (Bugs11 C1).
 (dead-threads-exit-procedure
  "(define saved #f)
(define-method body ()
  (bind-exit (k)
    (if saved
        (begin (saved 'answered-through-a-dead-threads-exit) 'not-reached)
        (begin (set! saved k) 'first-done))))
(define-method try (f)
  (handler-case (join-thread (make-thread f))
    ((<thread-error> condition: e) (format #f \"~a\" (thread-error-condition e)))))
(print (try body))
(dotimes (i 20000) (thread-yield))
(print (try body))
(define-method third-body ()
  (handler-bind (<warning> (method (c next) (next))) (saved 'x) 'not-reached))
(dotimes (i 20000) (thread-yield))
(print (try third-body))
(define next-saved #f)
(define calls 0)
(define-method handled ()
  (handler-case
    (handler-bind (<simple-error>
                   (method (c next)
                     (set! calls (+ calls 1))
                     (cond ((not next-saved) (set! next-saved next) (next))
                           ((= calls 2) (next-saved))
                           (else: (next)))))
      (error \"error number ~d\" calls))
    ((<error> condition: c) (format #f \"handled: ~a\" c))))
(print (try handled))
(dotimes (i 20000) (thread-yield))
(print (try handled))"
  "first-done
\"an exit procedure was called after its bind-exit returned\"
\"an exit procedure was called after its bind-exit returned\"
\"handled: error number 0\"
\"handled: a next-handler was called outside its handler\"
"
  :compiler-only t)
)
