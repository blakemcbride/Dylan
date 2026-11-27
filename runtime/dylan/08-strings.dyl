module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Strings (chapter 12, "Operations on Strings"): <byte-string> and
;;; <unicode-string>, vectors of characters.

;;; <byte-string>
(define-method initial-state ((v <byte-string>)) (%vector-initial-state v))
(define-method next-state ((v <byte-string>) (i <integer>)) (%vector-next-state v i))
(define-method current-element ((v <byte-string>) (i <integer>)) (%vector-element v i))
(define-method (setter current-element) ((v <byte-string>) (i <integer>) new-value)
  (%vector-element-setter v i new-value))
(define-method final-state ((v <byte-string>)) (%vector-final-state v))
(define-method previous-state ((v <byte-string>) (i <integer>)) (%vector-previous-state v i))
(define-method size ((v <byte-string>)) (%vector-size v))
(define-method empty? ((v <byte-string>)) (zero? (%vector-size v)))
(define-method element ((v <byte-string>) index #key (default %no-default))
  (%vector-ref v index default))
(define-method (setter element) ((v <byte-string>) index new-value)
  (%vector-set v index new-value))
(define-method %library-size ((v <byte-string>)) (%vector-size v))
(define-method %library-element ((v <byte-string>) index default) (%vector-ref v index default))
(define-method %library-element-setter ((v <byte-string>) index new-value)
  (%vector-set v index new-value))
(define-method copy-sequence ((v <byte-string>) #key (start 0) end)
  (%check-start-end "copy-sequence: bad start: or end: for ~s: ~s ~s" v start end)
  (%copy-vector v start (or end (%vector-size v))))
(define-method =hash ((s <byte-string>)) (%string-hash s))

;;; <unicode-string>
(define-method initial-state ((v <unicode-string>)) (%vector-initial-state v))
(define-method next-state ((v <unicode-string>) (i <integer>)) (%vector-next-state v i))
(define-method current-element ((v <unicode-string>) (i <integer>)) (%vector-element v i))
(define-method (setter current-element) ((v <unicode-string>) (i <integer>) new-value)
  (%vector-element-setter v i new-value))
(define-method final-state ((v <unicode-string>)) (%vector-final-state v))
(define-method previous-state ((v <unicode-string>) (i <integer>)) (%vector-previous-state v i))
(define-method size ((v <unicode-string>)) (%vector-size v))
(define-method empty? ((v <unicode-string>)) (zero? (%vector-size v)))
(define-method element ((v <unicode-string>) index #key (default %no-default))
  (%vector-ref v index default))
(define-method (setter element) ((v <unicode-string>) index new-value)
  (%vector-set v index new-value))
(define-method %library-size ((v <unicode-string>)) (%vector-size v))
(define-method %library-element ((v <unicode-string>) index default) (%vector-ref v index default))
(define-method %library-element-setter ((v <unicode-string>) index new-value)
  (%vector-set v index new-value))
(define-method copy-sequence ((v <unicode-string>) #key (start 0) end)
  (%check-start-end "copy-sequence: bad start: or end: for ~s: ~s ~s" v start end)
  (%copy-vector v start (or end (%vector-size v))))
(define-method =hash ((s <unicode-string>)) (%string-hash s))

(define-method make ((class (singleton <byte-string>)) #key (size 0) (fill #\space))
  (%make-byte-string size fill))

(define-method make ((class (singleton <unicode-string>)) #key (size 0) (fill #\space))
  (%make-unicode-string size fill))

;;; <string> has no direct instances: make of it makes a <byte-string>,
;;; or a <unicode-string> if the fill does not fit in eight bits.
(define-method make ((class (singleton <string>)) #key (size 0) (fill #\space))
  (if (%wide-character? fill)
      (%make-unicode-string size fill)
      (%make-byte-string size fill)))

;;; Lexicographic order, by binary< on the characters; a strict prefix is
;;; the lesser.
(define-method binary< ((x <string>) (y <string>))
  (bind ((m (%library-size x)) (n (%library-size y)))
    (bind-methods ((compare (i)
                     (cond ((= i m) (binary< i n))
                           ((= i n) #f)
                           (else:
                            (bind ((a (%library-element x i %no-default))
                                   (b (%library-element y i %no-default)))
                              (cond ((binary< a b) #t)
                                    ((binary< b a) #f)
                                    (else: (compare (binary+ i 1)))))))))
      (compare 0))))

;;; A string of the library's own is read and written as the library
;;; reads and writes it, not by map, map-into and the iteration protocol,
;;; whose methods a program may add (Bugs02 B10, Bugs08 C14); a program's
;;; string, by them.  Each character is still converted by as-lowercase
;;; or as-uppercase (chapter 12).
(define %library-string?
  (method (s)
    (or (id? (%object-class s) <byte-string>) (id? (%object-class s) <unicode-string>))))

;;; F of each character of the library's string FROM, into TO
(define %convert-characters!
  (method (f from to)
    (dotimes (i (%vector-size from))
      (%vector-element-setter to i (f (%vector-element from i))))
    to))

(define %blank-string-like
  (method (s)
    (if (id? (%object-class s) <byte-string>)
        (%make-byte-string (%vector-size s) #\space)
        (%make-unicode-string (%vector-size s) #\space))))

(define-method as-lowercase ((s <string>))
  (if (%library-string? s)
      (%convert-characters! as-lowercase s (%blank-string-like s))
      (map as-lowercase s)))
(define-method as-uppercase ((s <string>))
  (if (%library-string? s)
      (%convert-characters! as-uppercase s (%blank-string-like s))
      (map as-uppercase s)))

(define-generic-function as-lowercase! (string))
(define-method as-lowercase! ((s <string>))
  (if (%library-string? s) (%convert-characters! as-lowercase s s) (map-into s as-lowercase s)))

(define-generic-function as-uppercase! (string))
(define-method as-uppercase! ((s <string>))
  (if (%library-string? s) (%convert-characters! as-uppercase s s) (map-into s as-uppercase s)))
