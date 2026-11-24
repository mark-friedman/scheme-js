;;; Hoot's prelude for the canonical R7RS suite -- written for this project,
;;; not upstream's: upstream's runner has no Hoot.
;;;
;;; Hoot compiles a program to WebAssembly, run by its JavaScript runtime on a
;;; JavaScript engine. It takes a program only if the program begins with its
;;; import declaration, so this goes after the program's (the column's wrapper
;;; says `preludeAfterImports`), and the program's imports must give what it
;;; uses: `(scheme base)`, which every program imports, has `string-append`.
;;; The rest of what `common.scm` calls Hoot has, so this only names it.

(define (this-scheme-implementation-name) "hoot")
