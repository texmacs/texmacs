
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : debug-widgets.scm
;; DESCRIPTION : Debugging widgets
;; COPYRIGHT   : (C) 2013  Joris van der Hoeven
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(texmacs-module (debug debug-widgets))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Preferences
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (refresh-console . x)
  (refresh-now "console-widget-categories")
  (noop))

(define-preferences
  ("console details" "normal" refresh-console)
  ("console size" "100" refresh-console))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Message selection
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (message-type m)
  (cond ((string-ends? m "-error") (string-drop-right m 6))
        ((string-ends? m "-warning") (string-drop-right m 8))
        ((string-ends? m "-bench") (string-drop-right m 6))
        ((string-starts? m "debug-") (string-drop m 6))
        (else m)))

(define (list-message-types kind)
  (let* ((l (tree-children (get-debug-messages kind 100)))
         (t (make-ahash-table)))
    (for (m l)
      (ahash-set! t (message-type (tree->string (tree-ref m 0))) #t))
    (sort (ahash-set->list t) string<=?)))

(define (message-among? m selected)
  (let* ((k (tm-ref m 0))
         (s (tm-ref m 1)))
    (and (tree-atomic? k)
         (tree-atomic? s)
         (in? (message-type (tree->string k)) selected))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Build a document with the list of all messages of a certain kind
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (build-message m)
  (let* ((k (tm->stree (tm-ref m 0)))
         (s (utf8->cork (tm->stree (tm-ref m 1))))
         (t (tm->stree (tm-ref m 2))))
    (cond ((and (!= t "") (== (get-preference "console details") "detailed"))
           `(document ,(build-message `(tuple ,(tm-ref m 0) ,(tm-ref m 1) ""))
                      (indent (small ,t))))
          ((string-ends? k "-error")
           `(with "color" "#e02020" (concat "Error: " ,s)))
          ((string-ends? k "-warning")
           `(with "color" "dark magenta" (concat "Warning: " ,s)))
          ((string-ends? k "-bench")
           `(with "color" "dark blue" ,s))
          (else s))))

(define (messages->document kind selected)
  (let* ((n (or (string->number (get-preference "console size")) 100))
         (all-ms (tree-children (get-debug-messages kind n)))
         (sel-ms (list-filter all-ms (cut message-among? <> selected))))
    `(document
       (with "language" "verbatim" "font-family" "tt" "par-par-sep" "0fn"
             (document
               ,@(map build-message sel-ms))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The main console widget
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define console-active? (make-ahash-table))
(tm-define console-categories (make-ahash-table))

(tm-widget ((console-widget kind))
  (refreshable "console-widget-categories"
    (responsive-tabs
      (responsive-tab (text "All")
        (texmacs-output
          (messages->document kind (ahash-ref console-categories kind))
          '(style "generic")))
      (loop (cat (ahash-ref console-categories kind))
        (responsive-tab (text (upcase-first cat))
          (texmacs-output
            (messages->document kind (list cat))
            '(style "generic")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Automatic updates of consoles
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(tm-define console-updating? #f)
(tm-define console-update-pending? #f)
(tm-define console-errors? #f)
(tm-define console-warnings? #f)
(tm-define console-open-pending? #f)
(tm-define console-closed-time -10000)

(define (console-auto-open-ready?)
  (and (not (ahash-ref console-active? "Error messages"))
       (>= (- (texmacs-time) console-closed-time) 1000)))

(tm-define (update-consoles)
  (dynamic-wind
    (lambda () (set! console-updating? #t))
    (lambda ()
      (let ((errors? console-errors?)
            (warnings? console-warnings?))
        (set! console-errors? #f)
        (set! console-warnings? #f)
        (for (kind (ahash-set->list console-active?))
          (let* ((new (list-message-types kind)))
            (ahash-set! console-categories kind new)))
        (when (nnull? (ahash-set->list console-active?))
          (refresh-console))
        (when (and (or (and errors?
                            (get-boolean-preference "open console on errors"))
                       (and warnings?
                            (get-boolean-preference "open console on warnings")))
                   (not console-open-pending?)
                   (console-auto-open-ready?))
          (set! console-open-pending? #t)
          (delayed
            (:idle 1)
            (set! console-open-pending? #f)
            (when (console-auto-open-ready?)
              (open-error-messages))))))
    (lambda () (set! console-updating? #f))))

(tm-define (notify-debug-message channel)
  (when (string-ends? channel "-error")
    (set! console-errors? #t))
  (when (string-ends? channel "-warning")
    (set! console-warnings? #t))
  (when (and (not console-updating?)
             (not console-update-pending?))
    (set! console-update-pending? #t)
    (delayed
      (:idle 100)
      (set! console-update-pending? #f)
      (when (not console-updating?)
        (update-consoles)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; User interface
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (open-console kind)
  (when (not (ahash-ref console-active? kind))
    (ahash-set! console-active? kind #t)
    (ahash-set! console-categories kind (list-message-types kind))
    (let ((prev-updating? console-updating?))
      (dynamic-wind
        (lambda () (set! console-updating? #t))
        (lambda ()
          (top-window (console-widget kind) kind
                      (lambda x
                        (ahash-remove! console-active? kind)
                        (when (== kind "Error messages")
                          (set! console-closed-time (texmacs-time))))))
        (lambda () (set! console-updating? prev-updating?))))))

(tm-define (open-debug-console)
  (open-console "Debugging console"))

(tm-define (open-error-messages)
  (open-console "Error messages"))
