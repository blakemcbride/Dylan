module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; <table> (chapter 12, "Operations on Tables"): a hash table, its keys
;;; compared with = and hashed with =hash (chapter 9).  The buckets are a
;;; vector of lists of (key . value) pairs.  The iteration state is a list:
;;; the bucket index, and the rest of that bucket from the current pair on.

(define-class <table> (<mutable-explicit-key-collection>)
  (%buckets type: <simple-object-vector> init-function: (method () (%make-vector 16 '())))
  (%count type: <integer> init-value: 0))

(define-method make ((class (singleton <table>)) #rest arguments #key) (%make <table>))

(define %bucket-index
  (method (t key)
    (bind ((hash (=hash key)))
      ;; Chapter 9: =hash answers an integer
      (unless (%instance? hash <integer>)
        (error "=hash: the hash code is not an integer: ~s" hash))
      (modulo hash (%vector-size (%buckets t))))))

(define %table-find
  (method (t key)
    (bind-methods ((walk (l)
                     (cond ((id? l '()) #f)
                           ((%element= (car (car l)) key) (car l))
                           (else: (walk (cdr l))))))
      (walk (%vector-element (%buckets t) (%bucket-index t key))))))

(define %table-grow
  (method (t)
    (bind ((old (%buckets t)))
      (when (binary< (binary* 2 (%vector-size old)) (%count t))
        (bind ((new (%make-vector (binary* 4 (%vector-size old)) '())))
          (set! (%buckets t) new)
          ;; Each bucket's list by its pairs, not by a program's methods on
          ;; the iteration protocol (Bugs09 B1)
          (dotimes (i (%vector-size old))
            (for ((l (%vector-element old i) (cdr l))) ((id? l '()))
              (bind ((entry (car l))
                     (k (%bucket-index t (car entry))))
                (%vector-element-setter new k (cons entry (%vector-element new k)))))))))))

(define-method size ((t <table>)) (%count t))

(define %table-element
  (method (t key default)
    (bind ((entry (%table-find t key)))
      (cond (entry (cdr entry))
            ((id? default %no-default) (error "element: the table has no key ~s" key))
            (else: default)))))

(define-method element ((t <table>) key #key (default %no-default))
  (%table-element t key default))

;;; Setting the element of a key the table does not have adds it.
(define %table-element-setter
  (method (t key new-value)
    (bind ((entry (%table-find t key)))
      (if entry
          (%set-cdr! entry new-value)
          (begin
            (bind ((k (%bucket-index t key)))
              (%vector-element-setter (%buckets t) k
                                      (cons (cons key new-value) (%vector-element (%buckets t) k))))
            (set! (%count t) (binary+ (%count t) 1))
            (%table-grow t)
            new-value)))))

(define-method (setter element) ((t <table>) key new-value)
  (%table-element-setter t key new-value))

;;; The library's own (04-collections.dyl), for a direct instance
(define-method %library-size ((t <table>))
  (if (id? (%object-class t) <table>) (%count t) (size t)))
(define-method %library-element ((t <table>) key default)
  (if (id? (%object-class t) <table>) (%table-element t key default) (next-method)))
(define-method %library-element-setter ((t <table>) key new-value)
  (if (id? (%object-class t) <table>) (%table-element-setter t key new-value) (next-method)))

(define-generic-function remove-key! (table key))
(define-method remove-key! ((t <table>) key)
  (bind ((k (%bucket-index t key)))
    (bind ((bucket (%vector-element (%buckets t) k)))
      (when (%table-find t key)
        (%vector-element-setter (%buckets t) k
                                (%list-choose (method (entry) (not (%element= (car entry) key))) bucket))
        (set! (%count t) (binary- (%count t) 1)))
      t)))

;;; Iteration

(define %table-from
  (method (t i)
    (bind ((buckets (%buckets t)))
      (bind-methods ((scan (i)
                       (cond ((not (binary< i (%vector-size buckets))) #f)
                             ((id? (%vector-element buckets i) '()) (scan (binary+ i 1)))
                             (else: (cons i (%vector-element buckets i))))))
        (scan i)))))

(define %table-next
  (method (t state)
    (if (id? (cdr (cdr state)) '())
        (%table-from t (binary+ (car state) 1))
        (cons (car state) (cdr (cdr state))))))

(define-method initial-state ((t <table>)) (%table-from t 0))
(define-method next-state ((t <table>) (state <pair>)) (%table-next t state))
(define-method current-element ((t <table>) (state <pair>)) (cdr (car (cdr state))))
(define-method current-key ((t <table>) (state <pair>)) (car (car (cdr state))))
(define-method (setter current-element) ((t <table>) (state <pair>) new-value)
  (%set-cdr! (car (cdr state)) new-value))

(define-method key-sequence ((t <table>))
  (for ((state (%initial-state t) (%next-state t state))
        (keys '() (cons (%current-key t state) keys)))
       ((not state) keys)))

;;; The keys of T, a table of the library's own, as its iteration gives
;;; them, read directly (Bugs08 B6)
(define %table-keys
  (method (t)
    (for ((state (%table-from t 0) (%table-next t state))
          (keys '() (cons (car (car (cdr state))) keys)))
         ((not state) keys))))

;;; as a table: the collection's keys, each with its element (chapter 11).
(define-method as ((class (singleton <table>)) (c <collection>))
  (cond ((%instance? c <table>) c)
        ;; An unbounded range or a circular list has no end
        ((%endless c) (%check-range-bounded "as" c))
        (else:
         (bind ((t (%make <table>)))
           (for ((l (%sequence-list (%library-key-sequence c)) (cdr l)))
                ((id? l '()) t)
             (%library-element-setter t (car l) (%library-element c (car l) %no-default)))))))

;;; map-into a table: the keys of the sources, which the table gains if it
;;; lacks them (chapter 12).  Sources that all have no end give it keys
;;; without end, as map's would.
(define-method map-into ((t <table>) (f <function>) (c <collection>) #rest more)
  (bind ((collections (cons c more)))
    (%check-some-bounded "map-into" collections)
    (for ((l (%sequence-list (%common-keys collections)) (cdr l)))
         ((id? l '()) t)
      (bind ((key (car l)))
        (%library-element-setter
         t key
         (apply f (%list-map (method (c) (%library-element c key %no-default)) collections)))))))

;;; Chapter 11: the copy is made by make of the class-for-copy.
(define-method shallow-copy ((t <table>))
  (bind ((copy (%make-empty (%library-class-for-copy t))))
    (for ((state (%initial-state t) (%next-state t state)))
         ((not state) copy)
      (%library-element-setter copy (%current-key t state) (%current-element t state)))))
