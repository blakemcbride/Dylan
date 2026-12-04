;;;; -*- Mode: Lisp -*-
;;;;
;;;;              Copyright 1992 Digital Equipment Corporation
;;;;                         All Rights Reserved
;;;;
;;;; Permission to use, copy, and modify this software and its documentation is
;;;; hereby granted only under the following terms and conditions.  Both the
;;;; above copyright notice and this permission notice must appear in all copies
;;;; of the software, derivative works or modified versions, and any portions
;;;; thereof, and both notices must appear in supporting documentation.
;;;;
;;;; Users of this software agree to the terms and conditions set forth herein,
;;;; and hereby grant back to Digital a non-exclusive, unrestricted, royalty-free
;;;; right and license under any changes, enhancements or extensions made to the
;;;; core functions of the software, including but not limited to those affording
;;;; compatibility with other hardware or software environments, but excluding
;;;; applications which incorporate this software.  Users further agree to use
;;;; their best efforts to return to Digital any such changes, enhancements or
;;;; extensions that they make and inform Digital of noteworthy uses of this
;;;; software.  Correspondence should be provided to Digital at:
;;;;
;;;;			Director, Cambridge Research Lab
;;;;			Digital Equipment Corp
;;;;			One Kendall Square, Bldg 700
;;;;			Cambridge MA 02139
;;;;
;;;; This software may be distributed (but not offered for sale or transferred
;;;; for compensation) to third parties, provided such third parties agree to
;;;; abide by the terms and conditions of this notice.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS" AND DIGITAL EQUIPMENT CORP. DISCLAIMS ALL
;;;; WARRANTIES WITH REGARD TO THIS SOFTWARE, INCLUDING ALL IMPLIED WARRANTIES OF
;;;; MERCHANTABILITY AND FITNESS.   IN NO EVENT SHALL DIGITAL EQUIPMENT
;;;; CORPORATION BE LIABLE FOR ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL
;;;; DAMAGES OR ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR
;;;; PROFITS, WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS
;;;; ACTION, ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS
;;;; SOFTWARE.
;;;;
;;;; The Common Lisp translation is Copyright 2026 Blake McBride.  It is a
;;;; derivative work of Thomas and is governed by the notice above; see
;;;; ../LICENSE.
;;;;
;;;; Specializations for the string and byte-string types.
;;;;                        (was Thomas's src/runtime-collections-string.scm)

(in-package #:dylan)

(define-as-conversion <byte-string>
  (lambda (class collection)
    (declare (ignore class))
    (check-as-bounded collection)
    (if (true? (library-instance? collection <byte-string>))
        collection
        ;; The elements as the iteration gives them, then a string of that
        ;; many, as the compiled library's as makes it: a list's iteration
        ;; may be a program's, and its size its pairs' (Bugs09 B1)
        (let ((characters
                (iterate->list
                 (lambda (character)
                   ;; Its elements must be characters, as for element-setter.
                   (unless (and (characterp character) (< (char-code character) 256))
                     (dylan-call dylan/error
                                 "a <byte-string> holds only 8-bit characters: ~s"
                                 character))
                   character)
                 collection)))
          (coerce characters 'simple-string)))))

;;; Chapter 12: <unicode-string> (see MAKE-UNICODE-STRING in compat.lisp)
(define-as-conversion <unicode-string>
  (lambda (class collection)
    (declare (ignore class))
    (check-as-bounded collection)
    (if (unicode-string? collection)
        collection
        ;; Its characters directly, not by way of a <byte-string>, which
        ;; cannot hold those above code 255.
        (let ((characters (iterate->list
                           (lambda (element)
                             (unless (characterp element)
                               (dylan-call dylan/error
                                           "a string holds only characters: ~s"
                                           element))
                             element)
                           collection)))
          ;; (REPLACE's value may be the string's simple data vector.)
          (let ((string (make-unicode-string (length characters))))
            (replace string characters)
            string)))))

;;; <string> has no direct instances: a string of characters that do not
;;; all fit in eight bits is a <unicode-string>, any other a <byte-string>
;;; (chapter 12).

(defun wide-character-p (x)
  "Whether X is a character above code 255, as the compiled library's
%wide-character? answers it: an error for an instance of a program's
subclass of <character>, which is not a character (Bugs10 L14)."
  (cond ((characterp x) (> (char-code x) 255))
        ((subclass? (get-type x) <character>)
         (dylan-call dylan/error "not a character: ~s" x))))

(defun string-class-for (class elements)
  "The class to make for CLASS holding the list ELEMENTS: <unicode-string>
for <string> if any of them is a character above code 255, else CLASS."
  (if (and (eq class <string>) (some #'wide-character-p elements))
      <unicode-string>
      class))

(defun check-byte-character (string character &optional (prefix ""))
  "Signal an error, as the compiler to C does, if CHARACTER is to go into
STRING and is not a character, or STRING is a <byte-string> and its code is
above 255."
  (cond ((and (simple-string-p string)
              (not (and (characterp character) (< (char-code character) 256))))
         (dylan-call dylan/error
                     (concatenate 'string prefix
                                  "a <byte-string> holds only 8-bit characters: ~s")
                     character))
        ((not (characterp character))
         (dylan-call dylan/error
                     (concatenate 'string prefix "a string holds only characters: ~s")
                     character))))

(defun string-like (original result)
  "The string RESULT, made from ORIGINAL, as a string of ORIGINAL's class."
  (if (unicode-string? original) (as-unicode-string result) result))

(defun copy-string-like (string)
  "A new string of STRING's class with its characters."
  (string-like string (copy-seq string)))

(define-as-conversion <string>
  (lambda (class collection)
    (check-as-bounded collection)
    (if (true? (library-instance? collection <string>))
        collection
        ;; The elements' list read by its pairs, as the compiled
        ;; library's %from-list reads it (Bugs09 B1)
        (let ((elements (iterate->list #'identity collection)))
          (sequence-of-class (let ((class (string-class-for class elements)))
                               (if (eq class <string>) <byte-string> class))
                             elements)))))

;;;
;;; BYTE-STRING MAKE yields a Lisp string
;;;
;;; size keyword overrides inherited dimensions keyword (which is not used)
;;;
(defun make-dylan-string (unicode? next-method rest)
  "make of a <byte-string>, or with UNICODE? a <unicode-string>, given
the keyword arguments REST."
  (dylan%keyword-validate next-method rest '(:size :fill))
  (let* ((size (dylan%find-keyword rest :size (lambda () 0)))
         (have-fill? t)
         (fill (dylan%find-keyword rest :fill
                                   (lambda () (setf have-fill? nil) nil))))
    (when (or (not (integerp size)) (minusp size))
      (dylan-call dylan/error
                  "make: size: must be a non-negative integer: ~s" size))
    ;; Both kinds are strings of Lisp characters, 4 bytes each (Bugs10 L2)
    (check-room size 4)
    (when have-fill?
      (if unicode?
          (unless (characterp fill)
            (dylan-call dylan/error "make: fill: must be a character: ~s" fill))
          (check-byte-character "" fill "make: ")))
    ;; As in the compiler to C, the fill is a space unless given.
    (let ((fill (if have-fill? fill #\Space)))
      (if unicode?
          (make-unicode-string size fill)
          (make-string size :initial-element fill)))))

(add-method
 dylan/make
 (dylan%dylan-callable->method
  (make-param-list `((string ,(dylan%make-singleton <byte-string>)))
                   nil nil '(:size :fill))
  (lambda (multiple-values next-method class &rest rest)
    (declare (ignore multiple-values class))
    (make-dylan-string nil next-method rest))))

;;;
;;; STRING SPECIALIZED MAKE
;;; <string> makes a <byte-string>, or a <unicode-string> if the fill does
;;; not fit in eight bits
;;;
(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((string ,(dylan%make-singleton <string>))) nil nil :any)
  (lambda (class &rest rest)
    (declare (ignore class))
    ;; The library's own make, not a program's method, as the compiled
    ;; library makes one (Bugs09 L5)
    (apply #'library-make
           (if (wide-character-p (dylan%find-keyword rest :fill (lambda () nil)))
               <unicode-string>
               <byte-string>)
           rest))))

;;;
;;; UNICODE-STRING SPECIALIZED MAKE, whose fill: may be any character
;;;
(add-method
 dylan/make
 (dylan%dylan-callable->method
  (make-param-list `((unicode ,(dylan%make-singleton <unicode-string>)))
                   nil nil '(:size :fill))
  (lambda (multiple-values next-method class &rest rest)
    (declare (ignore multiple-values class))
    (make-dylan-string t next-method rest))))

;;;
;;; FUNCTIONS FOR COLLECTIONS (page 99)
;;;
(add-method dylan/size (one-arg 'string <byte-string> #'length))
(add-method dylan/size (one-arg 'string <unicode-string> #'length))

(dolist (class (list <byte-string> <unicode-string>))
  (add-method dylan/empty?
              (one-arg 'string class (lambda (s) (bool (zerop (length s)))))))

;;;;
;;;; Functions for Sequences (page 104)
;;;;
(add-method
 dylan/concatenate
 (dylan%function->method
  (make-param-list `((byte-string ,<byte-string>)) nil 'rest nil)
  (lambda (string-1 &rest rest)
    (check-bounded "concatenate" rest)
    ;; Byte strings, most often, at once, if the class-for-copy is
    ;; <byte-string>; else as any sequence, as the compiled library has it
    (let ((class (library-class-for-copy string-1)))
      (if (and (eq class <byte-string>)
               (every (lambda (s) (eq (get-type s) <byte-string>)) rest))
          ;; A new string, even of one argument (chapter 12)
          (let ((result (copy-seq string-1)))
            (dolist (s rest result)
              (setf result (concatenate 'string result s))))
          (concatenate-as-class class (cons string-1 rest)))))))


;;;; Operations on Strings (page 119)

;;; Chapter 12: strings compare "lexicographically, using binary< on
;;; corresponding elements", as the compiled library does: by CL's STRING<
;;; while binary< has only its predefined methods on characters.
(defun string-binary< (a b)
  (if (and *fast-character-compare* (stringp a) (stringp b))
      (bool (string< a b))
      (let ((m (library-size a))
            (n (library-size b)))
        (loop for i from 0
              do (cond ((= i m) (return (bool (< i n))))
                       ((= i n) (return (bool nil)))
                       (t (let ((x (library-element a i))
                                (y (library-element b i)))
                            (cond ((true? (dylan-call dylan/binary< x y))
                                   (return (bool t)))
                                  ((true? (dylan-call dylan/binary< y x))
                                   (return (bool nil)))))))))))

(add-method dylan/binary<
            (dylan%function->method two-strings #'string-binary<))

;;; The generic function DYLAN/AS-LOWERCASE is defined in
;;; runtime-methods.lisp.

;;; Chapter 12: as-lowercase of a string "is equivalent to (map
;;; as-lowercase string)", and as-lowercase! to (map-into string
;;; as-lowercase string); so for as-uppercase.  CL's CHAR-DOWNCASE and
;;; CHAR-UPCASE do it while the two have only their predefined methods on
;;; characters (runtime-fast-paths.lisp).
(defvar *fast-character-case* nil)

(defun convert-characters (f from to)
  "F, a Dylan function, of each character of FROM, a string of the
library's own, stored into TO, which is as long, as the library stores
them: not by map, map-into or the iteration protocol, whose methods a
program may add, as the compiled library's %convert-characters! (Bugs10
L6).  TO."
  (dotimes (index (length from) to)
    (library-element-setter to index (dylan-call f (char from index)))))

(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/as-lowercase
   (dylan%function->method
    (make-param-list `((byte-string ,class)) nil nil nil)
    (lambda (string)
      (if *fast-character-case*
          (string-like string (map 'string #'char-downcase string))
          (convert-characters dylan/as-lowercase string (copy-string-like string)))))))

(defparameter dylan/as-lowercase!
  (dylan%generic-fn 'as-lowercase! one-string nil))

(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/as-lowercase!
   (dylan%function->method
    (make-param-list `((byte-string ,class)) nil nil nil)
    (lambda (string)
      (if *fast-character-case*
          (do ((index 0 (+ index 1)))
              ((>= index (length string)) string)
            (setf (char string index) (char-downcase (char string index))))
          (convert-characters dylan/as-lowercase string string))))))

;;; The generic function DYLAN/AS-UPPERCASE is defined in
;;; runtime-methods.lisp.

(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/as-uppercase
   (dylan%function->method
    (make-param-list `((byte-string ,class)) nil nil nil)
    (lambda (string)
      ;; A <byte-string> holds only 8-bit characters, and the upper case of
      ;; y with diaeresis (code 255) is not one: an error, as in a compiled
      ;; program.
      (if *fast-character-case*
          (string-like string
                       (map 'string
                            (lambda (c)
                              (let ((upper (char-upcase c)))
                                (check-byte-character string upper)
                                upper))
                            string))
          (convert-characters dylan/as-uppercase string (copy-string-like string)))))))

(defparameter dylan/as-uppercase!
  (dylan%generic-fn 'as-uppercase! one-string nil))

(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/as-uppercase!
   (dylan%function->method
    (make-param-list `((byte-string ,class)) nil nil nil)
    (lambda (string)
      (if *fast-character-case*
          (do ((index 0 (+ index 1)))
              ((>= index (length string)) string)
            (let ((upper (char-upcase (char string index))))
              (check-byte-character string upper)
              (setf (char string index) upper)))
          (convert-characters dylan/as-uppercase string string))))))

;;; A program's string is converted by map and map-into, as in a compiled
;;; program (Bugs10 B4); the library's own by the methods above.
(dolist (entry (list (cons dylan/as-lowercase dylan/map)
                     (cons dylan/as-uppercase dylan/map)
                     (cons dylan/as-lowercase! dylan/map-into)
                     (cons dylan/as-uppercase! dylan/map-into)))
  (destructuring-bind (generic . mapper) entry
    (add-method
     generic
     (dylan%function->method
      (make-param-list `((string ,<string>)) nil nil nil)
      (let ((convert (if (member generic (list dylan/as-lowercase dylan/as-lowercase!))
                         dylan/as-lowercase
                         dylan/as-uppercase)))
        (if (eq mapper dylan/map)
            (lambda (string) (dylan-call dylan/map convert string))
            (lambda (string) (dylan-call dylan/map-into string convert string))))))))

;;; PREVIOUS-STATE for strings is the array method: string states are
;;; index vectors.  (The Scheme had a method here specialized on integer
;;; states, which no string state ever is.)

;;;
;;; Collection Keys
;;;
(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/element
   (element-method
    class
    (lambda (multiple-values next-method string-value index &rest rest)
      (declare (ignore multiple-values))
      (dylan%keyword-validate next-method rest '(:default))
      (let ((size (length string-value)))
        (if (and (>= index 0) (< index size))
            (char string-value index)
            ;; N.B. the Scheme passed the LIST (default:) as the keyword to
            ;; look for rather than the keyword itself, so the default: value
            ;; was never found; fixed.
            (dylan%find-keyword
             rest :default
             (lambda ()
               (dylan-call
                dylan/error
                "element: there is no element at the index ~s"
                index)))))))))

;;;
;;; Mutable Collections
;;;
(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/setter/current-element/
   (dylan%function->method
    (make-param-list `((byte-string ,class) (state ,<integer>)
                       (new-value ,<object>))
                     nil nil nil)
    (lambda (the-string state new-value)
      (unless (< -1 state (length the-string)) (index-out-of-range state))
      (check-byte-character the-string new-value)
      (setf (char the-string state) new-value)
      new-value))))

(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/setter/element/
   (dylan%function->method
    (make-param-list `((byte-string ,class) (index ,<object>)
                       (new-value ,<object>))
                     nil nil nil)
    (lambda (string key new-value)
      (let ((index (index-key key)))
       (unless (and index (< -1 index (length string)))
        (dylan-call dylan/error
                    "element: there is no element at the index ~s"
                    key))
      (check-byte-character string new-value)
      (setf (char string index) new-value)
      new-value)))))
