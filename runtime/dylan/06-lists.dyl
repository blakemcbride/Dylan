module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Lists (chapter 12, "Operations on Lists").  cons, list, car and cdr
;;; are the runtime's.  A list's iteration state is the pair whose car is
;;; the current element.

;;; A list ends in ().  Walking onto any other tail that is not a pair, the
;;; list is improper: design note 16 makes that a <type-error>, of the tail.
(define %improper-list-tail (method (tail) (%runtime-type-error tail <list>)))

(define-method initial-state ((l <list>)) (if (%pair? l) l #f))
(define-method next-state ((l <list>) (state <pair>))
  (bind ((rest (cdr state)))
    (cond ((%pair? rest) rest)
          ((id? rest '()) #f)
          (else: (%improper-list-tail rest)))))
(define-method current-element ((l <list>) (state <pair>)) (car state))
(define-method (setter current-element) ((l <list>) (state <pair>) new-value)
  (%set-car! state new-value))

(define-method class-for-copy ((l <list>)) <list>)

;;; size: #f for a circular list (tortoise and hare).  An improper list
;;; has no size; design note 16 makes it a <type-error>, of the tail that
;;; is not a list.
(define %list-size
  (method (l)
    (bind-methods ((end (tail n) (if (id? tail '()) n (%improper-list-tail tail)))
                   (loop (slow fast n)
                     (cond ((not (%pair? fast)) (end fast n))
                           ((not (%pair? (cdr fast))) (end (cdr fast) (binary+ n 1)))
                           ((and (binary< 0 n) (id? (cdr (cdr fast)) (cdr slow))) #f)
                           (else: (loop (cdr slow) (cdr (cdr fast)) (binary+ n 2))))))
      (if (%pair? l)
          (if (id? (cdr l) l) #f (loop l l 0))
          0))))

(define-method size ((l <list>)) (%list-size l))
(define-method %library-size ((l <list>)) (%list-size l))

(define-method empty? ((l <list>)) (not (%pair? l)))

(define %list-element
  (method (l index default)
    (bind-methods ((walk (l k)
                     (cond ((not (%pair? l))
                            (cond ((not (id? l '())) (%improper-list-tail l))
                                  ((id? default %no-default)
                                   (error "element: there is no element at the index ~s" index))
                                  (else: default)))
                           ((zero? k) (car l))
                           (else: (walk (cdr l) (binary- k 1))))))
      ;; A key that denotes no index (%INDEX-KEY) has no element, with no
      ;; walk of the list.
      (bind ((i (%index-key index)))
        (if (or (not i) (negative? i))
            (walk '() 0)
            (walk l i))))))

(define-method element ((l <list>) index #key (default %no-default))
  (%list-element l index default))
(define-method %library-element ((l <list>) index default)
  (%list-element l index default))

(define %list-element-setter
  (method (l index new-value)
    (bind-methods ((walk (l k)
                     (cond ((not (%pair? l))
                            (if (id? l '())
                                (error "element: there is no element at the index ~s" index)
                                (%improper-list-tail l)))
                           ((zero? k) (%set-car! l new-value))
                           (else: (walk (cdr l) (binary- k 1))))))
      (bind ((i (%index-key index)))
        (if (or (not i) (negative? i))
            (walk '() 0)
            (walk l i))))))

(define-method (setter element) ((l <list>) index new-value)
  (%list-element-setter l index new-value))
(define-method %library-element-setter ((l <list>) index new-value)
  (%list-element-setter l index new-value))

(define-method make ((class (singleton <list>)) #key (size 0) (fill #f))
  (unless (and (%instance? size <integer>) (not (negative? size)))
    (error "make: size: must be a non-negative integer: ~s" size))
  (for ((i 0 (binary+ i 1))
        (l '() (cons fill l)))
       ((not (binary< i size)) l)))

(define-method make ((class (singleton <empty-list>)) #rest arguments #key) '())

(define (setter car) (method (pair object) (%set-car! pair object)))
(define (setter cdr) (method (pair object) (%set-cdr! pair object)))

(define caar (method (l) (car (car l))))
(define cadr (method (l) (car (cdr l))))
(define cdar (method (l) (cdr (car l))))
(define cddr (method (l) (cdr (cdr l))))
(define caaar (method (l) (car (car (car l)))))
(define caadr (method (l) (car (car (cdr l)))))
(define cadar (method (l) (car (cdr (car l)))))
(define caddr (method (l) (car (cdr (cdr l)))))
(define cdaar (method (l) (cdr (car (car l)))))
(define cdadr (method (l) (cdr (car (cdr l)))))
(define cddar (method (l) (cdr (cdr (car l)))))
(define cdddr (method (l) (cdr (cdr (cdr l)))))

(define (setter caar) (method (l v) (%set-car! (car l) v)))
(define (setter cadr) (method (l v) (%set-car! (cdr l) v)))
(define (setter cdar) (method (l v) (%set-cdr! (car l) v)))
(define (setter cddr) (method (l v) (%set-cdr! (cdr l) v)))
(define (setter caaar) (method (l v) (%set-car! (car (car l)) v)))
(define (setter caadr) (method (l v) (%set-car! (car (cdr l)) v)))
(define (setter cadar) (method (l v) (%set-car! (cdr (car l)) v)))
(define (setter caddr) (method (l v) (%set-car! (cdr (cdr l)) v)))
(define (setter cdaar) (method (l v) (%set-cdr! (car (car l)) v)))
(define (setter cdadr) (method (l v) (%set-cdr! (car (cdr l)) v)))
(define (setter cddar) (method (l v) (%set-cdr! (cdr (car l)) v)))
(define (setter cdddr) (method (l v) (%set-cdr! (cdr (cdr l)) v)))

;;; list* : the last argument is the tail.  The list is built from its
;;; front, each pair's cdr set as the next is made, so that a long one does
;;; not exhaust the stack.
(define list*
  (method (#rest arguments)
    (if (id? arguments '())
        '()
        (bind ((head (cons '() '())))
          (bind-methods ((build (last l)
                           (if (id? (cdr l) '())
                               (%set-cdr! last (car l))
                               (bind ((next (cons (car l) '())))
                                 (%set-cdr! last next)
                                 (build next (cdr l))))))
            (build head arguments)
            (cdr head))))))

;;; append: copies every list but the last, which the result shares, from
;;; its front, as list* is built.
(define-generic-function append (list #rest more-lists))
(define-method append ((l <list>) #rest more)
  ;; In a loop, front to back: any number of lists
  (bind ((head (cons '() '())))
    (bind-methods ((join (last lists)
                     ;; LAST is the result's last pair so far
                     (if (id? (cdr lists) '())
                         (%set-cdr! last (car lists))
                         (join (copy-into last (car lists)) (cdr lists))))
                   (copy-into (last l)
                     ;; Answers the new last pair
                     (cond ((%pair? l)
                            (bind ((next (cons (car l) '())))
                              (%set-cdr! last next)
                              (copy-into next (cdr l))))
                           ((id? l '()) last)
                           (else: (%improper-list-tail l)))))
      (join head (cons l more))
      (cdr head))))

(define-generic-function find-pair (item list #key test))
(define-method find-pair (item (l <list>) #key (test id?))
  (bind-methods ((element-list (e)
                   (unless (%instance? e <list>) (error "find-pair: ~s is not a list" e)))
                 ;; The elements after the match must be lists too (chapter
                 ;; 12): those of a circular list once each, until FAST,
                 ;; a step at a time, meets SLOW, half as fast
                 (check-rest (fast slow half?)
                   (cond ((id? fast '()) #t)
                         ((not (%pair? fast)) (%improper-list-tail fast))
                         (else:
                          (element-list (car fast))
                          (bind ((slow (if half? (cdr slow) slow)))
                            (unless (id? (cdr fast) slow)
                              (check-rest (cdr fast) slow (not half?)))))))
                 (walk (l)
                   (cond ((id? l '()) #f)
                         ((not (%pair? l)) (%improper-list-tail l))
                         (else:
                          (element-list (car l))
                          (if (and (%pair? (car l)) (test item (car (car l))))
                              (begin (check-rest (cdr l) l #f) (car l))
                              (walk (cdr l)))))))
    (walk l)))

;;; For lists, member? answers the tail whose car matched.
(define-method member? (value (l <list>) #key (test id?)) (%list-member? value l test))

(define %list-member?
  (method (value l test)
    (bind-methods ((walk (l)
                     (cond ((id? l '()) #f)
                           ((not (%pair? l)) (%improper-list-tail l))
                           ((test value (car l)) l)
                           (else: (walk (cdr l))))))
      (walk l))))

;;; Chapter 12: add's result shares no structure with the list.
(define %list-add
  (method (l new-element)
    (%check-range-bounded "add" l)
    (bind ((head (cons new-element '())))
      (bind-methods ((copy (last l)
                       (if (%pair? l)
                           (bind ((next (cons (car l) '())))
                             (%set-cdr! last next)
                             (copy next (cdr l)))
                           (%set-cdr! last l))))
        (copy head l))
      head)))
(define-method add ((l <list>) new-element) (%list-add l new-element))
(define-method add! ((l <list>) new-element) (cons new-element l))

(define-method remove! ((l <list>) value #key (test id?) count)
  (%check-range-bounded "remove!" l)
  (%remove-elements l value test count))

(define-method reverse ((l <list>))
  (%check-range-bounded "reverse" l)
  (bind-methods ((loop (l r)
                   (cond ((%pair? l) (loop (cdr l) (cons (car l) r)))
                         ((id? l '()) r)
                         (else: (%improper-list-tail l)))))
    (loop l '())))

(define-method reverse! ((l <list>))
  (bind-methods ((loop (l r)
                   (cond ((%pair? l)
                          (bind ((next (cdr l))) (%set-cdr! l r) (loop next l)))
                         ((id? l '()) r)
                         (else: (%improper-list-tail l)))))
    (loop l '())))

;;; Dotted lists are = when their elements and final cdrs are.  Two lists
;;; are walked by their pairs to the end, as in the interactive
;;; implementation, not by a program's methods on the iteration protocol
;;; (Bugs09 B1).
(define-method binary= ((x <list>) (y <list>))
  (if (and (%pair? x) (%pair? y))
      (and (= (car x) (car y)) (= (cdr x) (cdr y)))
      (and (id? x '()) (id? y '()))))

;;; =hash of a list: a proper one's is any sequence's of its elements; a
;;; dotted one hashes as though its final tail were one more element; and
;;; a circular one, which is = only to one with the same elements, by its
;;; first two, as the interactive implementation hashes an unbounded
;;; collection (tortoise and hare, as size).
(define-method =hash ((l <pair>))
  (bind-methods ((circular? (slow fast)
                   (cond ((not (%pair? fast)) #f)
                         ((not (%pair? (cdr fast))) #f)
                         ((id? (cdr (cdr fast)) (cdr slow)) #t)
                         (else: (circular? (cdr slow) (cdr (cdr fast)))))))
    (bind ((limit (if (circular? l l) 2 #f)))
      (for ((p l (cdr p))
            (i 0 (binary+ i 1))
            (h 0 (%logand (binary+ h (%entry-hash i (=hash (car p))))
                          72057594037927935)))
           ((or (not (%pair? p)) (id? i limit))
            (if (or limit (id? p '()))
                h
                (%logand (binary+ h (%entry-hash i (=hash p))) 72057594037927935)))))))
