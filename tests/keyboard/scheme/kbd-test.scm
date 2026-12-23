;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; MODULE      : kbd-test.scm
;; DESCRIPTION : TeXmacs side of the keyboard shortcut test (tests/keyboard)
;; COPYRIGHT   : (C) 2026  TeXmacs developers
;;
;; This file is loaded with "texmacs -x" by tests/keyboard/kbd_test.py.
;;
;; For every shortcut of the test plan, the driver
;;   1. computes the concrete key sequence for the current look and feel,
;;   2. asks the platform injector to type it with real (native) key events,
;;   3. records the key strings which reach the editor ("keyboard-press"),
;;   4. compares them with the expected key sequence.
;;
;; While the test runs, all keystrokes are captured and NOT executed, so that
;; no command (quit, dialogs, ...) is triggered and the document stays empty.
;;
;; Communication with the injector uses files in $TMKBD_DIR:
;;   request.txt + request.go    written by TeXmacs, one stroke per line:
;;                               "stroke<TAB>MODS<TAB>KEY" with MODS made of
;;                               the letters S, C, A, M (TeXmacs modifiers)
;;                               and KEY a UTF-8 character or a key name
;;                               ("reset" and "populate-menus" are commands)
;;   response.txt + response.go  written by the injector, one line per stroke:
;;                               "ok<TAB>description" or "error<TAB>message"
;;   menu-actions.txt            (optional) written by the injector: native
;;                               menu items which the keys would have run
;;
;; Environment: TMKBD_DIR, TMKBD_PLAN (Scheme list of (id kind source)),
;;              TMKBD_RESULTS (output), TMKBD_DEBUG ("1" for traces),
;;              TMKBD_SETTLE (milliseconds to wait for late keys),
;;              TMKBD_POPULATE_MENUS ("1" to open all menus once first)
;;
;; This software falls under the GNU general public license version 3 or later.
;; It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
;; in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Capturing keys
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define tmkbd-capturing? #f)
(define tmkbd-captured '())

(tm-define (keyboard-press key time)
  (:require tmkbd-capturing?)
  (when tmkbd-debug?
    (display* "TMKBD-KEY " key "\n"))
  (set! tmkbd-captured (cons key tmkbd-captured)))

(define (tmkbd-pre-edit? k)
  (and (string? k) (string-starts? k "pre-edit:")))

(define (tmkbd-real-keys)
  (filter (lambda (k) (not (tmkbd-pre-edit? k))) (reverse tmkbd-captured)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define tmkbd-debug? (== (getenv "TMKBD_DEBUG") "1"))
(define tmkbd-dir (getenv "TMKBD_DIR"))

(define (tmkbd-file name)
  (system->url (string-append tmkbd-dir "/" name)))

(define (tmkbd-exists? name)
  (url-exists? (tmkbd-file name)))

(define (tmkbd-remove name)
  (when (tmkbd-exists? name)
    (system-remove (tmkbd-file name))))

(define (tmkbd-join l sep)
  (cond ((null? l) "")
        ((null? (cdr l)) (car l))
        (else (string-append (car l) sep (tmkbd-join (cdr l) sep)))))

(define (tmkbd-sanitize s)
  (string-replace (string-replace (string-replace s "\t" "\\t") "\n" "\\n")
                  (list->string (list (integer->char 31))) "?"))

(define tmkbd-sep (list->string (list (integer->char 31))))

(define tmkbd-env-settle
  (let ((s (getenv "TMKBD_SETTLE")))
    (if (and s (string->number s)) (string->number s) 150)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Key sequences
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define tmkbd-named-keys
  '("space" "tab" "return" "enter" "escape" "backspace" "delete" "insert"
    "home" "end" "pageup" "pagedown" "left" "right" "up" "down"
    "F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12"
    "F13" "F14" "F15" "F16" "F17" "F18" "F19" "F20"))

(define (tmkbd-rev src)
  (or (kbd-find-rev-binding src)
      (let ((obj (string->object src)))
        (and (pair? obj) (== (car obj) 'kbd-select-if-active)
             (pair? (cdr obj))
             (kbd-find-rev-binding (object->string (list (cadr obj))))))))

(define (tmkbd-concrete kind src)
  (cond ((== kind "shortcut")
         (let ((r (tmkbd-rev src)))
           (if (string? r) (kbd-post-rewrite (kbd-pre-rewrite r) #f) "")))
        ((== kind "key*") src)
        (else (kbd-post-rewrite (kbd-pre-rewrite src) #f))))

(define (tmkbd-split-stroke s)
  ;; returns (mods . base), mods being a string of letters among SCAMH
  (let loop ((mods "") (rest s))
    (if (and (> (string-length rest) 2)
             (== (string-ref rest 1) #\-)
             (in? (string-ref rest 0) '(#\S #\C #\A #\M #\H)))
        (loop (string-append mods (substring rest 0 1))
              (substring rest 2 (string-length rest)))
        (cons mods rest))))

(define (tmkbd-base-char base)
  ;; character typed for a base key (as a UTF-8 string), or #f
  ;; NB: in key strings, printable ASCII characters keep their ASCII meaning
  ;; (e.g. "`" is the backquote key, not the Cork left quote)
  (cond ((== base "<less>") "<")
        ((== base "<gtr>") ">")
        ((and (== (string-length base) 1)
              (>= (char->integer (string-ref base 0)) 32)
              (< (char->integer (string-ref base 0)) 127))
         base)
        ((== (string-length base) 1) (cork->utf8 base))
        ((and (string-starts? base "<") (string-ends? base ">")
              (!= (cork->utf8 base) base))
         (cork->utf8 base))
        (else #f)))

(define (tmkbd-typeable-stroke? s)
  (let* ((sp (tmkbd-split-stroke s)) (mods (car sp)) (base (cdr sp)))
    (and (not (string-index mods #\H))
         (or (in? base tmkbd-named-keys) (tmkbd-base-char base)))))

(define (tmkbd-strokes k)
  (filter (lambda (s) (!= s "")) (string-tokenize-by-char k #\space)))

(define (tmkbd-normalize-key k)
  ;; normalize symbolic characters in key strings ("<less>" -> "<")
  (let* ((sp (tmkbd-split-stroke k)) (mods (car sp)) (base (cdr sp))
         (prefix (apply string-append
                        (map (lambda (c) (string c #\-))
                             (string->list mods)))))
    (cond ((== base "<less>") (string-append prefix "<"))
          ((== base "<gtr>") (string-append prefix ">"))
          (else k))))

(define (tmkbd-shift-letter k)
  ;; "M-S-x" (documentation notation) is typed as Command+Shift+x, which
  ;; TeXmacs represents as "M-X"
  (let* ((sp (tmkbd-split-stroke k)) (mods (car sp)) (base (cdr sp)))
    (if (and (string-index mods #\S) (== (string-length base) 1)
             (char-lower-case? (string-ref base 0)))
        (string-append
         (apply string-append
                (map (lambda (c) (string c #\-))
                     (filter (lambda (c) (!= c #\S)) (string->list mods))))
         (string (char-upcase (string-ref base 0))))
        k)))

(define (tmkbd-canonical keys)
  ;; canonical form of a list of keys, as used by the editor for lookups
  ;; (modifier order, escape prefixes, ...)
  (if (null? keys) ""
      (kbd-post-rewrite
       (tmkbd-join (map tmkbd-shift-letter (map tmkbd-normalize-key keys)) " ")
       #f)))

(define (tmkbd-request-line stroke)
  (let* ((sp (tmkbd-split-stroke stroke)) (mods (car sp)) (base (cdr sp)))
    (string-append "stroke\t" mods "\t"
                   (if (in? base tmkbd-named-keys) base (tmkbd-base-char base))
                   "\n")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Talking to the injector
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (tmkbd-send-request lines)
  (tmkbd-remove "response.go")
  (tmkbd-remove "response.txt")
  (string-save (apply string-append lines) (tmkbd-file "request.txt"))
  (string-save "go\n" (tmkbd-file "request.go")))

(define (tmkbd-wait-response timeout cont)
  ;; calls (cont lines) with the lines of the response, or (cont #f)
  (let ((start (texmacs-time)))
    (let poll ()
      (cond ((tmkbd-exists? "response.go")
             (let ((s (string-load (tmkbd-file "response.txt"))))
               (tmkbd-remove "response.go")
               (tmkbd-remove "response.txt")
               (cont (filter (lambda (l) (!= l ""))
                             (string-tokenize-by-char s #\newline)))))
            ((> (- (texmacs-time) start) timeout)
             (cont #f))
            (else (delayed (:pause 10) (poll)))))))

(define (tmkbd-command lines cont)
  (tmkbd-send-request lines)
  (tmkbd-wait-response 10000 cont))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Running one test
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define tmkbd-results '())

(define (tmkbd-record id status concrete expected received info)
  (set! tmkbd-results
        (cons (string-append id "\t" status "\t"
                             (tmkbd-sanitize concrete) "\t"
                             (tmkbd-sanitize (tmkbd-join expected " ")) "\t"
                             (tmkbd-join (map tmkbd-sanitize received) tmkbd-sep)
                             "\t" (tmkbd-sanitize info) "\n")
              tmkbd-results)))

(define (tmkbd-menu-actions)
  ;; native menu items which keys would have run (they are not run, see
  ;; "Native menus" in injectors/macos/kbd_inject.m)
  (if (not (tmkbd-exists? "menu-actions.txt")) '()
      (let ((s (string-load (tmkbd-file "menu-actions.txt"))))
        (tmkbd-remove "menu-actions.txt")
        (filter (lambda (l) (!= l ""))
                (string-tokenize-by-char s #\newline)))))

(define (tmkbd-wait-keys n timeout cont)
  ;; wait until n keys arrived (or timeout), then let late keys arrive
  (let ((start (texmacs-time)))
    (let poll ()
      (if (or (>= (length (tmkbd-real-keys)) n)
              (> (- (texmacs-time) start) timeout))
          (delayed (:pause tmkbd-env-settle) (cont))
          (delayed (:pause 10) (poll))))))

(define (tmkbd-test-one item cont)
  (let* ((id (car item))
         (kind (cadr item))
         (src (caddr item))
         (concrete (tmkbd-concrete kind src))
         (strokes (tmkbd-strokes concrete)))
    (cond ((== kind "prefix")
           (tmkbd-record id "skip" concrete '() '() "prefix notation")
           (cont))
          ((== concrete "")
           (tmkbd-record id "skip" concrete '() '() "no key bound to command")
           (cont))
          ((or (null? strokes) (string-ends? concrete "-"))
           (tmkbd-record id "skip" concrete '() '() "modifier notation")
           (cont))
          ((not (list-and (map tmkbd-typeable-stroke? strokes)))
           (tmkbd-record id "skip" concrete '() '() "not a key sequence")
           (cont))
          (else
           (when tmkbd-debug? (display* "TMKBD-BEGIN " id " " concrete "\n"))
           (tmkbd-command
            (list "reset\n")
            (lambda (resp0)
              (delayed
                (:pause 30)
                (set! tmkbd-captured '())
                (tmkbd-menu-actions)
                (tmkbd-type-and-check id concrete strokes cont))))))))

(define (tmkbd-type-and-check id concrete strokes cont)
  (tmkbd-command
   (map tmkbd-request-line strokes)
   (lambda (resp)
     (let* ((expected (map tmkbd-normalize-key strokes))
            (errors (if resp
                        (filter (lambda (l) (string-starts? l "error")) resp)
                        (list "error\tno response from injector")))
            (info (tmkbd-join (or resp '()) " | ")))
       (if (nnull? errors)
           (begin
             (tmkbd-record id "error" concrete expected '()
                           (tmkbd-join errors " | "))
             (when tmkbd-debug? (display* "TMKBD-END " id "\n"))
             (cont))
           (tmkbd-wait-keys
            (length strokes) 1500
            (lambda ()
              (let* ((received (tmkbd-real-keys))
                     (all (reverse tmkbd-captured))
                     (menus (tmkbd-menu-actions))
                     (ok? (and (== (length received) (length expected))
                               (== (tmkbd-canonical received)
                                   (tmkbd-canonical expected))))
                     ;; "menu": a native menu item took the keys (it runs
                     ;; its command); the editor and a menu item both
                     ;; receiving the keys is a failure (command run twice)
                     (status (cond ((and ok? (null? menus)) "pass")
                                   ((and (not ok?) (nnull? menus)) "menu")
                                   (else "fail")))
                     (info* (if (null? menus) info
                                (string-append info " | native menu item: "
                                               (tmkbd-join menus ", ")))))
                (tmkbd-record id status concrete expected all info*)
                (when tmkbd-debug? (display* "TMKBD-END " id "\n"))
                (cont)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Main loop
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (tmkbd-finish)
  (string-save (apply string-append (reverse tmkbd-results))
               (system->url (getenv "TMKBD_RESULTS")))
  (set! tmkbd-capturing? #f)
  (string-save "done\n" (tmkbd-file "finished"))
  (delayed (:pause 200) (quit-TeXmacs-code 0)))

(define (tmkbd-run l)
  (if (null? l) (tmkbd-finish)
      (tmkbd-test-one (car l) (lambda () (tmkbd-run (cdr l))))))

(define (tmkbd-start)
  (let ((plan (string->object (string-load (system->url (getenv "TMKBD_PLAN"))))))
    (lazy-keyboard-force #t)
    (when tmkbd-debug?
      (debug-set "keyboard" #t)
      (debug-set "qt" #t))
    (set! tmkbd-capturing? #t)
    ;; activate the window first: on macOS, the menu bar of a window is
    ;; only installed once the window became the key window
    (tmkbd-command
     (list "reset\n")
     (lambda (resp0)
       (delayed
         (:pause 800)
         (if (== (getenv "TMKBD_POPULATE_MENUS") "1")
             (tmkbd-command
              (list "populate-menus\n")
              (lambda (resp)
                (tmkbd-record "menus" "info" "" '() '()
                              (tmkbd-join (or resp '("no response")) " | "))
                ;; let the menus be rebuilt before typing
                (delayed (:pause 500) (tmkbd-run plan))))
             (tmkbd-run plan)))))))

(define (tmkbd-wait-injector)
  ;; the injector creates "ready" when it is listening
  (let ((start (texmacs-time)))
    (let poll ()
      (cond ((tmkbd-exists? "ready") (tmkbd-start))
            ((> (- (texmacs-time) start) 30000)
             (string-save "error\tinjector not ready\n"
                          (system->url (getenv "TMKBD_RESULTS")))
             (quit-TeXmacs-code 2))
            (else (delayed (:pause 100) (poll)))))))

(delayed
  (:pause 1500)
  (tmkbd-wait-injector))
