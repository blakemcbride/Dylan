module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Characters (chapter 16), keywords and symbols (chapter 15).

(define-generic-function as-uppercase (object))
(define-method as-uppercase ((c <character>)) (%char-upcase c))

(define-generic-function as-lowercase (object))
(define-method as-lowercase ((c <character>)) (%char-downcase c))

;;; A character's integer is its Unicode code point.

(define-method as ((class (singleton <integer>)) (c <character>))
  (%character->integer c))

(define-method as ((class (singleton <character>)) (n <integer>))
  (%integer->character n))

;;; Symbols and keywords are not case sensitive, but keep the case they
;;; were first written in.

;;; A name with a character beyond a byte is a <unicode-string>.

(define %name-string
  (method (s)
    (if (or (%instance? s <byte-string>) (%instance? s <unicode-string>))
        s
        (as <unicode-string> s))))

(define-method as ((class (singleton <symbol>)) (s <string>))
  (%intern-symbol (%name-string s)))

(define-method as ((class (singleton <keyword>)) (s <string>))
  (%intern-keyword (%name-string s)))

(define-method as ((class (singleton <string>)) (s <symbol>)) (%symbol-name s))
(define-method as ((class (singleton <string>)) (k <keyword>)) (%symbol-name k))
(define-method as ((class (singleton <byte-string>)) (s <symbol>))
  (%as-byte-string (%symbol-name s)))
(define-method as ((class (singleton <byte-string>)) (k <keyword>))
  (%as-byte-string (%symbol-name k)))

;;; The name S, a new string, as a <byte-string>, by the library's own as,
;;; not by a program's as method (Bugs08 B6)
(define %as-byte-string
  (method (s)
    (if (%instance? s <byte-string>) s (%map-as <byte-string> identity (list s)))))
