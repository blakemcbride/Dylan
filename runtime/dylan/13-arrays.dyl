module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Arrays (chapter 12, "Operations on Arrays").  A vector is an array of
;;; one dimension; an array of any other number is a <%general-array>,
;;; its elements in row-major order in a <simple-object-vector>.  The keys
;;; of an array are sequences of indices.

(define-class <%general-array> (<array>)
  (%dimensions init-keyword: dimensions:)
  (%data type: <simple-object-vector> init-keyword: data:))

(define-method make ((class (singleton <array>)) #key dimensions (fill #f))
  (%make-array dimensions fill))

;;; The class-for-copy of an array not of one dimension makes an array as
;;; <array> does: never one whose slots are unset (Bugs10 B8)
(define-method make ((class (singleton <%general-array>)) #key dimensions (fill #f))
  (%make-array dimensions fill))

;;; As make makes an array; the library makes its own so, not by a
;;; program's make method (Bugs08 B6)
(define %make-array
 (method (dimensions fill)
  (unless dimensions (error "make: <array> requires dimensions:"))
  (unless (%instance? dimensions <sequence>)
    (error "make: the dimensions of an <array> are not non-negative integers: ~s"
           dimensions))
  ;; A list of the array's own: as may answer the caller's.  Made before
  ;; the dimensions are checked, so that an unbounded range is refused by
  ;; as, not read for ever.
  (bind ((dims (%list-map (method (d) d) (%list-of dimensions))))
    (unless (%list-every? (method (d) (and (%instance? d <integer>) (not (negative? d)))) dims)
      (error "make: the dimensions of an <array> are not non-negative integers: ~s"
             dimensions))
    (if (and (%pair? dims) (id? (cdr dims) '()))
        (%make-vector (car dims) fill)
        (%make <%general-array> dimensions: dims
               data: (%make-vector (%list-reduce binary* 1 dims) fill))))))

;;; A collection as an array: a vector of its elements, an array of one
;;; dimension.
(define-method as ((class (singleton <array>)) (c <collection>))
  (if (%instance? c <array>) c (%vector-of c)))

(define dimensions
  (method ((array <array>))
    ;; A copy: the array's own list is what it checks indices against
    (if (%instance? array <%general-array>)
        (%list-map (method (d) d) (%dimensions array))
        (list (%library-size array)))))

(define %row-major
  (method (array indices)
    (bind-methods ((index (dims indices k)
                     (cond ((and (id? dims '()) (id? indices '())) k)
                           ((or (id? dims '()) (id? indices '()))
                            (error "aref: the wrong number of indices for ~s" array))
                           ((not (and (%instance? (car indices) <integer>)
                                      (not (negative? (car indices)))
                                      (binary< (car indices) (car dims))))
                            (error "aref: the index ~s is out of bounds" (car indices)))
                           (else: (index (cdr dims) (cdr indices)
                                         (binary+ (binary* k (car dims)) (car indices)))))))
      (index (%dimensions array) indices 0))))

(define aref
  (method ((array <array>) #rest indices)
    (if (%instance? array <%general-array>)
        (%vector-element (%data array) (%row-major array indices))
        (if (and (%pair? indices) (id? (cdr indices) '()))
            (%library-element array (car indices) %no-default)
            (error "aref: the wrong number of indices for ~s" array)))))

(define (setter aref)
  (method ((array <array>) #rest indices-and-new-value)
    (when (id? indices-and-new-value '())
      (error "(setter aref): no new value given"))
    (bind ((new-value (car (%list-reverse indices-and-new-value)))
           (indices (%list-reverse (cdr (%list-reverse indices-and-new-value)))))
      (if (%instance? array <%general-array>)
          (%vector-element-setter (%data array) (%row-major array indices) new-value)
          (if (and (%pair? indices) (id? (cdr indices) '()))
              (%library-element-setter array (car indices) new-value)
              (error "aref: the wrong number of indices for ~s" array))))))

(define-method size ((a <%general-array>)) (%vector-size (%data a)))

;;; A copy has its own elements
(define-method shallow-copy ((a <%general-array>)) (%map-as <array> identity (list a)))

(define-method element ((a <%general-array>) (indices <sequence>) #key (default %no-default))
  (bind ((l (%list-of indices)))
    (if (and (= (%list-length l) (%list-length (%dimensions a)))
             (%list-every2? (method (i d) (and (%instance? i <integer>) (not (negative? i)) (binary< i d)))
                     l (%dimensions a)))
        (apply aref a l)
        (if (id? default %no-default)
            (error "element: there is no element at ~s" indices)
            default))))

(define-method (setter element) ((a <%general-array>) (indices <sequence>) new-value)
  (bind ((l (%list-of indices)))
    (unless (and (= (%list-length l) (%list-length (%dimensions a)))
                 (%list-every2? (method (i d) (and (%instance? i <integer>) (not (negative? i)) (binary< i d)))
                         l (%dimensions a)))
      (error "element: there is no element at ~s" indices))
    (apply (setter aref) a (%list-append l (list new-value)))))

;;; Row-major iteration; the state is the row-major index.
(define-method initial-state ((a <%general-array>)) (if (zero? (%vector-size (%data a))) #f 0))
(define-method next-state ((a <%general-array>) (i <integer>))
  (bind ((j (binary+ i 1))) (if (binary< j (%vector-size (%data a))) j #f)))
(define-method final-state ((a <%general-array>))
  (bind ((n (%vector-size (%data a)))) (if (zero? n) #f (binary- n 1))))
(define-method previous-state ((a <%general-array>) (i <integer>)) (if (zero? i) #f (binary- i 1)))
(define-method current-element ((a <%general-array>) (i <integer>)) (%vector-element (%data a) i))
(define-method (setter current-element) ((a <%general-array>) (i <integer>) new-value)
  (%vector-element-setter (%data a) i new-value))
;;; A key is a vector of the indexes, as in the interactive implementation
(define %general-array-key
  (method (a i)
    (bind-methods ((split (dims k)
                     (if (id? dims '())
                         '()
                         (bind ((inner (%list-reduce binary* 1 (cdr dims))))
                           (bind ((q r (%divide 3 k inner)))
                             (cons q (split (cdr dims) r)))))))
      (%vector-of (split (%dimensions a) i)))))
(define-method current-key ((a <%general-array>) (i <integer>))
  (%general-array-key a i))
