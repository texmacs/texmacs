;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : kbd-resolve.scm
;; DESCRIPTION : resolve the shortcuts found in the documentation
;; COPYRIGHT   : (C) 2026  TeXmacs developers
;;
;; This file is loaded with "texmacs -x" by tests/keyboard/extract_shortcuts.py.
;; For every documented shortcut it computes the concrete key sequence for the
;; current look and feel (exactly like the documentation renders <key|...>,
;; <key*|...> and <shortcut|...>) and the editing contexts in which the
;; sequence is bound.
;;
;; Input  (environment variable TMKBD_RESOLVE_IN):
;;   a Scheme list of (id kind source) triples
;; Output (environment variable TMKBD_RESOLVE_OUT):
;;   one line per item: id TAB concrete-keys TAB contexts
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (kbd-resolve-rev src)
  ;; like the documentation, but if (kbd-select-if-active cmd) has no
  ;; binding (some look and feels bind the plain command), try (cmd)
  (or (kbd-find-rev-binding src)
      (let ((obj (string->object src)))
        (and (pair? obj) (== (car obj) 'kbd-select-if-active)
             (pair? (cdr obj))
             (kbd-find-rev-binding (object->string (list (cadr obj))))))))

(define (kbd-resolve-concrete kind src)
  (cond ((== kind "shortcut")
         (let ((r (kbd-resolve-rev src)))
           (if (string? r) (kbd-post-rewrite (kbd-pre-rewrite r) #f) "")))
        ((== kind "key*") src)
        (else (kbd-post-rewrite (kbd-pre-rewrite src) #f))))

(define (kbd-resolve-strip-variants k)
  (cond ((string-ends? k " tab")
         (kbd-resolve-strip-variants (substring k 0 (- (string-length k) 4))))
        ((string-ends? k " S-tab")
         (kbd-resolve-strip-variants (substring k 0 (- (string-length k) 6))))
        (else k)))

(define (kbd-resolve-bound? k)
  (or (and (kbd-find-key-binding k) #t)
      (let ((b (kbd-resolve-strip-variants k)))
        (and (!= b k) (!= b "") (kbd-find-key-binding b) #t))))

;; Editing contexts: name, document body, path of the cursor tree
(define kbd-resolve-contexts
  '(("text"  (document "") ())
    ("math"  (document (math "")) (0 0))
    ("table" (document (tabular (table (row (cell "") (cell ""))
                                       (row (cell "") (cell "")))))
             (0 0 0 0 0))
    ("code"  (document (scm-code (document ""))) (0 0 0))))

(define (kbd-resolve-setup ctx)
  (let ((t (buffer-tree)))
    (tree-set! t (cadr ctx))
    (let ((sub (if (null? (caddr ctx)) t
                   (apply tree-ref (cons t (caddr ctx))))))
      (tree-go-to (or sub t) :start))))

(define (kbd-resolve-join l sep)
  (cond ((null? l) "")
        ((null? (cdr l)) (car l))
        (else (string-append (car l) sep (kbd-resolve-join (cdr l) sep)))))

(define (kbd-resolve-sanitize s)
  (string-replace (string-replace s "\t" " ") "\n" " "))

(define kbd-resolve-items '())
(define kbd-resolve-keys '())
(define kbd-resolve-found (make-ahash-table))

(define (kbd-resolve-check ctx)
  ;; the cursor has been placed in the context and the document retypeset
  (lazy-keyboard-force #t)
  (for-each
   (lambda (k)
     (when (and (string? k) (!= k "") (not (string-ends? k "-"))
                (kbd-resolve-bound? k))
       (ahash-set! kbd-resolve-found (cons (car ctx) k) #t)))
   kbd-resolve-keys))

(define (kbd-resolve-finish)
  (let ((lines
         (map (lambda (item k)
                (let* ((ctxs (filter
                              (lambda (c) (ahash-ref kbd-resolve-found (cons c k)))
                              (map car kbd-resolve-contexts))))
                  (string-append (car item) "\t" (kbd-resolve-sanitize k)
                                 "\t" (kbd-resolve-join ctxs ",") "\n")))
              kbd-resolve-items kbd-resolve-keys)))
    (string-save (apply string-append lines)
                 (system->url (getenv "TMKBD_RESOLVE_OUT"))))
  (kbd-resolve-setup (car kbd-resolve-contexts))
  (quit-TeXmacs-code 0))

(define (kbd-resolve-contexts-from l)
  (if (null? l) (kbd-resolve-finish)
      (begin
        (kbd-resolve-setup (car l))
        ;; let the editor typeset the document, so that the mode of the
        ;; cursor (text, math, ...) is up to date
        (delayed
          (:pause 400)
          (kbd-resolve-check (car l))
          (kbd-resolve-contexts-from (cdr l))))))

(define (kbd-resolve-main)
  (let* ((in (getenv "TMKBD_RESOLVE_IN")))
    (set! kbd-resolve-items (string->object (string-load (system->url in))))
    (lazy-keyboard-force #t)
    (set! kbd-resolve-keys
          (map (lambda (item)
                 (kbd-resolve-concrete (cadr item) (caddr item)))
               kbd-resolve-items))
    (kbd-resolve-contexts-from kbd-resolve-contexts)))

(delayed
  (:pause 1500)
  (kbd-resolve-main))
