module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; <range> (chapter 12, "Operations on Ranges"): arithmetic sequences,
;;; possibly unbounded.  Element i is from + i * by; the size is #f if the
;;; range has no bound.  The iteration state is the index.
;;;
;;; copy-sequence, reverse and intersection make a range of a range, with
;;; the same elements (chapter 12).  Of a range of floats, whose elements
;;; are rounded, the new range keeps the grid of the one it is made from:
;;; its element i is the grid's element base + stride * i, origin + (base +
;;; stride * i) * origin-by, computed as that range computes it.  Its from
;;; and by are still its first element and its step.  %origin is #f for any
;;; other range.

;;; The slots take no init-keywords: make of a program's subclass of
;;; <range> takes only the subclass's own, as for the other collections.
(define-class <range> (<sequence>)
  (%from init-value: 0)
  (%by init-value: 1)
  (%size init-value: #f)
  (%origin init-value: #f)
  (%origin-by init-value: 1)
  (%base init-value: 0)
  (%stride init-value: 1))

(define-method class-for-copy ((r <range>)) <list>)

;;; The largest range from FROM by BY such that no value is at or beyond
;;; UP-TO, none beyond THROUGH, and there are no more than SIZE values.
;;; range is a generic function (chapter 12).
(define-generic-function range (#key from up-to through by size))

;;; The library makes its ranges by %range, not by range or make, whose
;;; methods a program may add (Bugs08 B6).
(define-method range (#key (from 0) up-to through (by 1) size)
  (%range from up-to through by size))

(define %range
 (method (from up-to through by size)
  ;; Each bound and the step a real number, and size, if given, a count.
  (bind-methods ((check (name value optional?)
                   (unless (or (and optional? (not value)) (%instance? value <real>))
                     (error "range: ~a must be a real number: ~s" name value))))
    (check "from:" from #f)
    (check "up-to:" up-to #t)
    (check "through:" through #t)
    (check "by:" by #f))
  (unless (or (not size) (and (%instance? size <integer>) (not (negative? size))))
    (error "range: size: must be a non-negative integer: ~s" size))
  (bind ((count size) (beyond #f))
    (bind-methods ((limit (n) (when (or (not count) (binary< n count)) (set! count n))))
      ;; With by: 0 every value is FROM: the range is unbounded if FROM is
      ;; within the bound, and empty if not.
      ;; Of rationals, the counts are exact whatever the size of the bound
      ;; less FROM and of its quotient by BY (%range-steps).  Of floats,
      ;; the quotient is clamped at 0, and at SIZE if given, before it is
      ;; made an integer; a bound less FROM, both rational, is made a
      ;; float exactly, as BY's format.  Only a count beyond 63 bits that
      ;; neither SIZE nor the other bound limits is an integer overflow
      ;; (Bugs10 C4, C5).
      (bind-methods ((steps (kind bound)
                       (if (%list-every? (method (n) (%instance? n <rational>)) (list bound from by))
                           (bind ((n (%range-steps kind bound from by)))
                             (if n (limit n) (set! beyond #t)))
                           (bind ((q (%number-div (if (and (%instance? bound <rational>)
                                                           (%instance? from <rational>))
                                                      (%range-steps 6 bound from by)
                                                      (binary- bound from))
                                                  by)))
                             (cond ((if (id? kind 1) (not (binary< 0 q)) (binary< q 0)) (limit 0))
                                   ((and count (not (binary< q count))))
                                   ;; Beyond 63 bits; the other bound may limit it
                                   ((not (binary< q 4.611686018427387904e18)) (set! beyond #t))
                                   ((id? kind 1) (limit (%divide 1 q 1)))
                                   (else: (limit (binary+ (%divide 0 q 1) 1))))))))
        (when up-to
          (if (zero? by)
              (unless (binary< from up-to) (limit 0))
              (steps 1 up-to)))
        (when through
          (if (zero? by)
              (when (binary< through from) (limit 0))
              (steps 2 through)))
        (when (and beyond (not count)) (%integer-overflow)))
      (bind ((r (%make <range>)))
        (set! (%from r) from)
        (set! (%by r) by)
        (set! (%size r) count)
        r)))))

;;; Whether A, B and C are all integers
(define %integers?
  (method (a b c)
    (and (%instance? a <integer>) (%instance? b <integer>) (%instance? c <integer>))))

(define-method make ((class (singleton <range>)) #rest arguments)
  (apply range arguments))

;;; Of rationals, from + i * by exactly: an integer overflow only if the
;;; element is beyond 63 bits, not i * by (%range-steps); of a float and a
;;; rational, i * by exactly, rounded once, as the interactive
;;; implementation adds them (Bugs10 C5).
(define %range-element
  (method (r i)
    (cond ((%origin r)
           (%float-step (%origin r) (%range-steps 4 (%base r) i (%stride r)) (%origin-by r)))
          ((and (%rational? (%from r)) (%rational? (%by r))) (%range-steps 4 (%from r) i (%by r)))
          (else: (%float-step (%from r) i (%by r))))))

;;; Whether X is an integer or a ratio
(define %rational?
  (method (x) (or (%instance? x <integer>) (%instance? x <ratio>))))

;;; FROM + I * BY, of a real FROM, an integer I and a real BY, one of them a
;;; float
(define %float-step
  (method (from i by)
    (if (and (%instance? from <float>) (%rational? by))
        (%range-steps 7 from i by)
        (binary+ from (binary* i by)))))

;;; Whether R's elements are floats, rounded
(define %float-range?
  (method (r)
    (or (%origin r) (%instance? (%from r) <float>) (%instance? (%by r) <float>))))

;;; R's grid: its element K is origin + K * by
(define %grid-origin (method (r) (or (%origin r) (%from r))))
(define %grid-by (method (r) (if (%origin r) (%origin-by r) (%by r))))

;;; A range of N elements (#f, unbounded) of R, those at the indexes K0,
;;; K0 + D, K0 + 2D, ...: on R's grid if R is a range of floats.
(define %sub-range
  (method (r k0 d n)
    (if (%float-range? r)
        (bind ((s (%make <range>))
               (origin (%grid-origin r))
               (by (%grid-by r))
               (base (binary+ (%base r) (binary* (%stride r) k0)))
               (stride (binary* (%stride r) d)))
          (set! (%origin s) origin)
          (set! (%origin-by s) by)
          (set! (%base s) base)
          (set! (%stride s) stride)
          (set! (%from s) (binary+ origin (binary* base by)))
          (set! (%by s) (binary* stride by))
          (set! (%size s) n)
          s)
        ;; An empty range starts where it is cut from R, if that fits.
        (%range (if (id? n 0)
                    (or (%range-steps 5 (%from r) k0 (%by r)) (%from r))
                    (%range-element r k0))
                #f #f (binary* d (%by r)) n))))

;;; The index of R whose element is the grid's element K, if any
(define %grid-index
  (method (r k)
    (bind ((i (binary/ (binary- k (%base r)) (%stride r))))
      (and (%range-index? r i) i))))

(define %range-index?
  (method (r i)
    (and (%instance? i <integer>) (not (negative? i))
         (or (not (%size r)) (binary< i (%size r))))))

(define-method size ((r <range>)) (%size r))

;;; add and concatenate answer a list, the class-for-copy, as for any
;;; sequence (chapter 12); an unbounded range has no end to stop at.
;;; Whether a range is bounded is asked of the library's size, which for
;;; an instance of a program's subclass is its size method's answer.
(define-method add ((r <range>) new-element)
  (unless (%library-size r) (error "add: the range is unbounded"))
  (next-method))

(define-method add! ((r <range>) new-element)
  (unless (%library-size r) (error "add!: the range is unbounded"))
  (next-method))

(define-method concatenate ((r <range>) #rest more)
  (unless (%library-size r) (error "concatenate: the range is unbounded"))
  (next-method))

;;; add-new and add-new! of an unbounded range: the range itself if the
;;; element is a member, which member? can tell with id? or =; else add's
;;; error, as add would give (chapter 12), not a search with no end.
(define %add-new-unbounded
  (method (r new-element test)
    (if (and (or (id? test id?) (id? test =)) (%library-member? new-element r test))
        r
        (error "add: the range is unbounded"))))

(define-method add-new ((r <range>) new-element #key (test id?))
  (if (%library-size r) (next-method) (%add-new-unbounded r new-element test)))

(define-method add-new! ((r <range>) new-element #key (test id?))
  (if (%library-size r) (next-method) (%add-new-unbounded r new-element test)))

;;; sort and sort! of an unbounded range: as the range as a sequence
(define-method sort ((r <range>) #key (test <) stable)
  (unless (%library-size r) (error "as: the range is unbounded"))
  (next-method))

(define-method sort! ((r <range>) #key (test <) stable)
  (unless (%library-size r) (error "as: the range is unbounded"))
  (next-method))

;;; An unbounded range as another collection would have no end.  As a
;;; class that is no collection, it cannot be converted, bounded or not.
(define-method as ((class <class>) (r <range>))
  (if (or (%library-size r) (%instance? r class) (not (%subclass? class <collection>)))
      (next-method)
      (error "as: the range is unbounded")))

;;; A collection as a range: its numbers must go up or down by one step.
(define-method as ((class (singleton <range>)) (c <collection>))
  (if (%instance? c <range>)
      c
      (bind ((l (begin (%check-range-bounded "as" c) (%list-of c))))
        (cond ((id? l '()) (%empty-range))
              ((id? (cdr l) '()) (%range (car l) #f #f 1 1))
              ((not (%list-every? (method (x) (%instance? x <number>)) l))
               (error "as: the elements of ~s are not numbers" c))
              (else:
               (bind ((step (binary- (car (cdr l)) (car l))))
                 (for ((prev (car (cdr l)) (car rest))
                       (rest (cdr (cdr l)) (cdr rest)))
                      ((id? rest '())
                       (%range (car l) #f #f step (%list-length l)))
                   (unless (= (binary- (car rest) prev) step)
                     (error "as: the elements of ~s are not in steps" c)))))))))
(define-method empty? ((r <range>)) (and (%size r) (zero? (%size r))))

(define %range-ref
  (method (r key default)
    (bind ((index (%index-key key)))
      (if (and index (%range-index? r index))
          (%range-element r index)
          (if (id? default %no-default)
              (error "element: there is no element at the index ~s" key)
              default)))))

(define-method element ((r <range>) key #key (default %no-default))
  (%range-ref r key default))

;;; The library's own (04-collections.dyl), for a direct instance
(define-method %library-size ((r <range>))
  (if (id? (%object-class r) <range>) (%size r) (size r)))
(define-method %library-element ((r <range>) key default)
  (if (id? (%object-class r) <range>) (%range-ref r key default) (next-method)))

;;; Of an instance of a program's subclass, by the iteration protocol, as
;;; for any sequence
(define-method last ((r <range>) #key (default %no-default))
  (cond ((not (id? (%object-class r) <range>)) (next-method))
        ((not (%size r)) (error "last: the sequence is unbounded"))
        ((zero? (%size r))
         (if (id? default %no-default) (error "last: the sequence is empty") default))
        (else: (%range-element r (binary- (%size r) 1)))))

(define-method initial-state ((r <range>)) (if (%range-index? r 0) 0 #f))
(define-method next-state ((r <range>) (i <integer>))
  (bind ((j (binary+ i 1)) (n (%size r)))
    (if (or (not n) (binary< j n)) j #f)))
(define-method current-element ((r <range>) (i <integer>)) (%range-element r i))
(define-method final-state ((r <range>))
  (unless (%size r) (error "final-state: the range is unbounded"))
  (if (zero? (%size r)) #f (binary- (%size r) 1)))
(define-method previous-state ((r <range>) (i <integer>)) (if (zero? i) #f (binary- i 1)))

;;; member?'s test is id? unless given (chapter 12, design note 18).  With
;;; id? or = the range's arithmetic answers, so that it terminates on an
;;; unbounded range too: VALUE is a member if some index K has an element
;;; the same as VALUE -- id? to it, or = -- K found exactly, by rationals.
;;; Any other test is tried on each element, which only a bounded range
;;; has an end to.
(define-method member? (value (r <range>) #key (test id?)) (%range-member? value r test))

;;; member? as the library answers it of its own collections, not by a
;;; program's member? method (Bugs08 B6); of any other collection,
;;; member? itself.
(define %library-member?
  (method (value c test)
    (bind ((class (%object-class c)))
      (cond ((or (id? class <pair>) (id? class <empty-list>)) (%list-member? value c test))
            ((id? class <range>) (%range-member? value c test))
            ((or (%library-vector? c) (id? class <deque>) (id? class <table>)
                 (id? class <%general-array>))
             (%collection-member? value c test))
            (else: (member? value c test: test))))))

(define %range-member?
 (method (value r test)
  (cond ((not (or (id? test id?) (id? test =)))
         (if (%size r)
             ;; #t, whatever true value the test answers
             (if (%list-any? (method (e) (test value e)) (%elements r)) #t #f)
             (error "member?: a test: on an unbounded range might not terminate")))
        ((not (%instance? value <real>)) #f)
        ((zero? (%by r))
         (and (%range-index? r 0) (test value (%from r)) #t))
        ((%float-range? r) (%float-range-member? value r test))
        ;; A range of integers: VALUE's index exactly, whatever the size of
        ;; VALUE less from.  The element there is VALUE's exact value; past
        ;; 63 bits, the index is of an unbounded range alone.
        ((and (%instance? (%from r) <integer>) (%instance? (%by r) <integer>) (%exact? value))
         (bind ((v (%exact value)))
           (and (%instance? v <integer>)
                (bind ((k (%range-steps 0 v (%from r) (%by r))))
                  (and k
                       (if (id? k #t) (not (%size r)) (%range-index? r k))
                       (test value v)
                       #t)))))
        ;; A range of rationals: VALUE's index exactly, however big VALUE
        ;; less from and its quotient by by (Bugs10 C5); the element there
        ;; is VALUE's exact value.
        ((%exact? value)
         (bind ((v (%exact value))
                (k (%range-steps 0 v (%from r) (%by r))))
           (and k
                (if (id? k #t) (not (%size r)) (%range-index? r k))
                (test value v)
                #t)))
        (else:
         (bind ((k (%float-range-key value r test)))
           (and (%instance? k <integer>)
                (%range-index? r k)
                (test value (%range-element r k))
                #t))))))

;;; Whether VALUE is an element of the range of floats R: one of the grid
;;; elements by the index (VALUE - origin) / by rounds to, an element
;;; being rounded, that is an element of R.  Its elements are floats: id?
;;; to no rational.
(define %float-range-member?
  (method (value r test)
    (and (or (not (id? test id?)) (%instance? value <float>))
         (bind ((q (%float-range-quotient value (%grid-origin r) (%grid-by r))))
           (and q
                (bind ((k (%divide 2 q 1)))
                  (%list-any? (method (d)
                                (bind ((i (%grid-index r (binary+ k d))))
                                  (and i (test value (%range-element r i)))))
                              '(0 -1 1)))
                #t)))))

;;; (VALUE - ORIGIN) / BY if its magnitude is below 4e18, else #f: found
;;; without overflowing, which would be an error, as the interactive
;;; implementation finds it (Bugs10 B11).  The difference overflows only
;;; if VALUE and ORIGIN differ in sign and their magnitudes sum past the
;;; largest float; the quotient only if BY is below 1 and the difference
;;; is not below 4e18 times it.
;;; A rational's magnitude is taken as a float's, and the difference of
;;; two rationals exactly, rounded once: neither is an integer overflow
;;; for the most negative integer or a ratio of large terms (Bugs11 C6).
(define %float-range-quotient
  (method (value origin by)
    (if (and (%instance? value <real>)
             (not (id? (negative? value) (negative? origin)))
             (binary< (binary- 1.7976931348623157e308 (%float-abs origin)) (%float-abs value)))
        #f
        (bind ((d (if (and (%rational? value) (%rational? origin) (%instance? by <float>))
                      (%range-steps 6 value origin by)
                      (binary- value origin))))
          (and (or (not (binary< (%float-abs by) 1))
                   (binary< (%float-abs d) (binary* 4.0e18 (%float-abs by))))
               (bind ((q (binary/ d by)))
                 (and (binary< (%abs q) 4.0e18) q)))))))

;;; The magnitude of the real X, a rational's as a <double-float>
(define %float-abs
  (method (x) (%abs (if (%rational? x) (binary* x 1.0) x))))

;;; A real, exactly: a float as the rational it holds
(define %exact
  (method (x) (if (%instance? x <float>) (%float->rational x) x)))

;;; Whether X's exact value is a rational of 63 bits: a float M * 2^E is
;;; if its denominator 2^-E, or M * 2^E, fits.
(define %exact?
  (method (x)
    (or (not (%instance? x <float>))
        (bind ((m e (%float-parts x)))
          (if (%number< e 0)
              (not (%number< e -61))
              (and (%number< e 62)
                   (bind ((limit (%ash 4611686018427387903 (%number-sub 0 e))))
                     (and (not (%number< limit m)) (not (%number< m (%number-sub 0 limit)))))))))))

;;; The index of the range R at which VALUE might be, when a float among
;;; VALUE and R's from and by is not a 63-bit rational: (VALUE - FROM) / BY
;;; in floats, if integral and an index of R; the element there is then
;;; tested.  An index beyond 63 bits, of an unbounded range, is an integer
;;; overflow.  A float is never id? to the rational elements of a range of
;;; rationals, nor a rational to a float range's.
(define %float-range-key
  (method (value r test)
    (bind ((from (%from r)) (by (%by r)))
      (if (and (id? test id?)
               (not (id? (%instance? value <float>)
                         (or (%instance? from <float>) (%instance? by <float>)))))
          #f
          (bind ((q (binary/ (binary- value from) by)))
            (and (integral? q)
                 (not (%number< q 0))
                 (or (not (%size r)) (%number< q (%size r)))
                 (if (%instance? q <float>) (%float->integer q) q)))))))

(define-method copy-sequence ((r <range>) #key (start 0) end)
  ;; START and END are indexes of R, END exclusive, as for any sequence
  (bind ((n (%size r)))
    (when (or (not (%instance? start <integer>)) (negative? start)
              (and n (binary< n start))
              (and end (or (not (%instance? end <integer>)) (binary< end start)
                           (and n (binary< n end)))))
      (error "copy-sequence: bad start: or end: for ~s: ~s ~s" r start end)))
  (bind ((stop (or end (%size r))))
    (%sub-range r start 1 (and stop (%max 0 (binary- stop start))))))

(define-method reverse ((r <range>))
  (unless (%size r) (error "reverse: the range is unbounded"))
  (%range-reverse r))

;;; The bounded range R reversed: the library's own, which reverse! uses,
;;; not a program's reverse (Bugs02 B10)
(define %range-reverse
  (method (r)
    (if (zero? (%size r))
        (%range (%from r) #f #f (%by r) 0)
        (%sub-range r (binary- (%size r) 1) -1 (%size r)))))

(define-method reverse! ((r <range>))
  (unless (%size r) (error "reverse!: the range is unbounded"))
  (bind ((reversed (%range-reverse r)))
    (set! (%from r) (%from reversed))
    (set! (%by r) (%by reversed))
    (set! (%origin r) (%origin reversed))
    (set! (%origin-by r) (%origin-by reversed))
    (set! (%base r) (%base reversed))
    (set! (%stride r) (%stride reversed))
    r))

;;; An unbounded range is = only to a range with the same start and step
;;; (a sequence's elements would never end), on the same grid, and its
;;; hash is of those.  A bounded range made on another's grid is compared
;;; by its elements.
(define-method =hash ((r <range>))
  (if (%size r)
      (next-method)
      (%entry-hash (=hash (%from r)) (=hash (%by r)))))

(define-method binary= ((x <range>) (y <range>))
  (cond ((not (= (%size x) (%size y))) #f)
        ((and (%size x) (or (%origin x) (%origin y))) (next-method))
        ((not (%size x))
         (and (= (%from x) (%from y)) (= (%by x) (%by y))
              (= (%grid-origin x) (%grid-origin y)) (= (%grid-by x) (%grid-by y))
              (= (%base x) (%base y)) (= (%stride x) (%stride y))))
        (else:
         (or (zero? (%size x))
             (and (= (%from x) (%from y))
                  (or (= (%size x) 1)
                      (= (%by x) (%by y))))))))

;;; The intersection of two ranges is a range, as the interactive
;;; implementation makes it (src/runtime-collections-range.lisp), and is
;;; found without walking an unbounded one.  The test is id? unless given;
;;; with any other than id? or =, the ranges are intersected as sequences.
;;; A range of rationals is a grid -- the numbers its start is congruent
;;; to modulo its step -- clipped to an interval, unbounded on one side if
;;; the range is; two meet in the grid of their common points, whose step
;;; is the least common multiple of theirs, clipped to both intervals, and
;;; run the way the first runs.  Ranges of floats are intersected as
;;; sequences: the elements of the first that are in the second, which
;;; must be at indexes in steps; if the second is bounded, only the
;;; elements of the first near it are tried (Bugs10 B2): those between its
;;; ends or, if it has far fewer elements than that, those next to each of
;;; its elements (Bugs11 B1).
(define-method intersection ((x <range>) (y <range>) #key (test id?))
  (if (or (id? test id?) (id? test =)) (%range-intersection x y test) (next-method)))

;;; The library's intersection of ranges, which a test other than id? or
;;; = leaves to the intersection of sequences
(define %range-intersection
 (method (x y test)
  (cond ((not (or (id? test id?) (id? test =))) (%sequence-intersection x y test))
        ((zero? (%by x))
         (if (%library-member? (%from x) y test)
             (%sub-range x 0 1 (%size x))
             (%empty-range)))
        ((zero? (%by y))
         (bind ((v (%from y)))
           (if (and (%library-member? v y id?) (%library-member? v x test))
               (%range (%range-match x v test) #f #f 1 1)
               (%empty-range))))
        ((%list-every? (method (n) (%instance? n <rational>)) (list (%from x) (%by x) (%from y) (%by y)))
         (%grid-intersection x y))
        ((%size y)
         (bind ((w (%range-window x y)))
           (if (binary< (%size y) (%divide 0 (%size w) 4))
               (%sparse-intersection w x y test)
               (%float-intersection w x y test))))
        ((%size x) (%float-intersection x x y test))
        (else: (error "intersection: unbounded ranges of floats: ~s ~s" x y)))))

(define %empty-range (method () (%range 0 #f #f 1 0)))

;;; The element of the range X, of a step not zero, that TEST, id? or =,
;;; finds the same as V, a member of X: V itself if the test is id? or all
;;; are integers; else the element at V's index, which = may find of
;;; another class (1.0 for 1).
(define %range-match
  (method (x v test)
    (if (or (id? test id?)
            (and (%instance? v <integer>) (%instance? (%from x) <integer>)
                 (%instance? (%by x) <integer>)))
        v
        (bind ((k (%divide 2 (binary/ (binary- v (%from x)) (%by x)) 1))
               (at? (method (i) (and (%range-index? x i) (test v (%range-element x i))))))
          (cond ((at? k) (%range-element x k))
                ((at? (binary- k 1)) (%range-element x (binary- k 1)))
                ((at? (binary+ k 1)) (%range-element x (binary+ k 1)))
                (else: v))))))

;;; The elements of the range X that may be in the bounded range Y: those
;;; between Y's lowest and highest, with one more at each end if found in
;;; floats.  Of an
;;; unbounded X, indexes from 4.0e18 on are of no element, as for member?;
;;; a bounded X's are found by halving its indexes, comparing elements,
;;; so that no quotient of a difference by its step can overflow where
;;; trying each element would not.
(define %range-window
  (method (x y)
    (if (%size x) (%bounded-window x y) (%unbounded-window x y))))

(define %bounded-window
  (method (x y)
    (bind ((lo hi (%range-interval y))
           (a count (%bounded-indexes x lo hi)))
      (if (zero? count)
          (%empty-range)
          (%sub-range x a 1 count)))))

;;; The first index and the count of the elements of the bounded range X
;;; from LO to HI, with one more at each end
(define %bounded-indexes
  (method (x lo hi)
    (bind ((n (%size x))
           (up? (positive? (%by x)))
           (l (%first-index x n (if up?
                                    (method (e) (not (binary< e lo)))
                                    (method (e) (not (binary< hi e))))))
           (r (binary- (%first-index x n (if up?
                                             (method (e) (binary< hi e))
                                             (method (e) (binary< e lo))))
                       1))
           (a (if (binary< 0 l) (binary- l 1) 0))
           (b (if (binary< (binary+ r 1) n) (binary+ r 1) (binary- n 1))))
      (if (binary< b a)
          (values 0 0)
          (values a (binary+ (binary- b a) 1))))))

;;; The first index below N of the range X whose element PRED holds of,
;;; PRED holding of every element after one it holds of; N if none
(define %first-index
  (method (x n pred)
    (bind-methods ((search (a b)
                     (if (binary< a b)
                         (bind ((m (binary+ a (%divide 0 (binary- b a) 2))))
                           (if (pred (%range-element x m))
                               (search a m)
                               (search (binary+ m 1) b)))
                         a)))
      (search 0 n))))

(define %unbounded-window
  (method (x y)
    (bind ((lo hi (%range-interval y)))
      (if (and (%rational? (%from x)) (%rational? (%by x)))
          (%exact-window x lo hi)
          (%float-window x lo hi)))))

;;; Of a range of rationals, the elements between LO and HI exactly, a
;;; float bound taken as the rational it holds: the bounds' format does
;;; not widen the window by rounding (Bugs10 B20).
(define %exact-window
  (method (x lo hi)
    (bind ((up? (positive? (%by x)))
           (a (%range-steps 1 (if up? lo hi) (%from x) (%by x)))
           (n (%range-steps 2 (if up? hi lo) (%from x) (%by x))))
      (if (or (not a) (not (binary< a 4000000000000000000)) (and n (not (binary< a n))))
          (%empty-range)
          (bind ((b (if (and n (binary< n 4000000000000000000)) n 4000000000000000000)))
            (%sub-range x a 1 (binary- b a)))))))

(define %float-window
  (method (x lo hi)
    (bind ((q1 (binary/ (binary- lo (%from x)) (%by x)))
           (q2 (binary/ (binary- hi (%from x)) (%by x)))
           (qa (if (binary< q1 q2) q1 q2))
           (qb (if (binary< q1 q2) q2 q1)))
      (if (or (binary< qb -1) (not (binary< qa 4.0e18)))
          (%empty-range)
          (bind ((a (if (binary< qa 1) 0 (binary- (%divide 0 qa 1) 1)))
                 (b (binary+ (%divide 1 (if (binary< qb 4.0e18) qb 4.0e18) 1) 1)))
            (%sub-range x a 1 (binary+ (binary- b a) 1)))))))

;;; The elements of W, the bounded range X or a part of it, that are in Y,
;;; as a range of W: their indexes must be in steps.  Only the first, the
;;; step and the count are kept, so that many need no memory.
(define %float-intersection
  (method (w x y test)
    (bind ((n (%size w))
           (first #f)
           (last #f)
           (d #f)
           (count 0))
      (for ((i 0 (binary+ i 1)))
           ((not (binary< i n)))
        (when (%library-member? (%range-element w i) y test)
          (cond ((not first) (set! first i))
                ((not d) (set! d (binary- i last)))
                ((not (= (binary- i last) d))
                 (error "intersection: the elements of ~s in ~s are not in steps" x y)))
          (set! last i)
          (set! count (binary+ count 1))))
      (cond ((not first) (%empty-range))
            ((not d) (%sub-range w first 1 1))
            (else: (%sub-range w first d count))))))

;;; As %float-intersection, of a part W that has many more elements than
;;; the bounded range Y: only W's elements next to each of Y's are tried,
;;; found by halving W's indexes, and Y is walked the way that meets them
;;; in W's order.
(define %sparse-intersection
  (method (w x y test)
    (bind ((m (%size y))
           (same? (id? (positive? (%by x)) (positive? (%by y))))
           (done -1)
           (first #f)
           (last #f)
           (d #f)
           (count 0))
      (for ((j 0 (binary+ j 1)))
           ((not (binary< j m)))
        (bind ((e (%range-element y (if same? j (binary- (binary- m 1) j))))
               (a c (%bounded-indexes w e e))
               (end (binary+ a c)))
          (for ((i (if (binary< done a) a (binary+ done 1)) (binary+ i 1)))
               ((not (binary< i end)))
            (when (%library-member? (%range-element w i) y test)
              (cond ((not first) (set! first i))
                    ((not d) (set! d (binary- i last)))
                    ((not (= (binary- i last) d))
                     (error "intersection: the elements of ~s in ~s are not in steps" x y)))
              (set! last i)
              (set! count (binary+ count 1)))
            (set! done i))))
      (cond ((not first) (%empty-range))
            ((not d) (%sub-range w first 1 1))
            (else: (%sub-range w first d count))))))

;;; The lowest and highest elements of R, #f where unbounded
(define %range-interval
  (method (r)
    (bind ((end (and (%size r) (%range-element r (binary- (%size r) 1)))))
      (if (positive? (%by r)) (values (%from r) end) (values end (%from r))))))

;;; C's integer overflow, for a result beyond 63 bits
(define %integer-overflow (method () (%range-steps 4 4611686018427387903 1 1)))

;;; Of rationals, whatever the size of the work, in C (%grid-point); a
;;; common point or step beyond 63 bits is an integer overflow (Bugs10
;;; C5).
(define %grid-intersection
  (method (x y)
    (bind ((d (if (%list-every? (method (n) (%instance? n <integer>))
                                (list (%from x) (%by x) (%from y) (%by y)))
                  1
                  (lcm (%denominator (%from x)) (%denominator (%by x))
                       (%denominator (%from y)) (%denominator (%by y)))))
           (grid (method (kind)
                   (%grid-point kind (%from x) (%by x) (%size x) (%from y) (%by y) (%size y) d)))
           (overflow (method (n) (if (id? n #t) (%integer-overflow) n))))
      (if (grid 3)
          (%empty-range)
          (bind ((first (overflow (grid 0)))
                 (last (overflow (grid 1)))
                 ;; The step of a single point is the period if it fits.
                 (period (or (grid 2)
                             (if (and first last (= first last))
                                 (%abs (%by x))
                                 (%integer-overflow)))))
            (cond ((and first last)
                   (if (positive? (%by x))
                       (%range first #f last period #f)
                       (%range last #f first (unary- period) #f)))
                  (first (%range first #f #f period #f))
                  (else: (%range last #f #f (unary- period) #f))))))))
