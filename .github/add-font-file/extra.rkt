#lang racket/base
(require racket/class
         racket/draw
         racket/file
         rackunit)

;; Fork-only checks for `add-font-file!` that need several font files;
;; drop this directory before sending the change upstream.
;;
;;   PLT_ADD_FONT_DIR = directory that contains
;;        Lobster-Regular.ttf        (family "Lobster")
;;        CrimsonText-Regular.ttf    (family "Crimson Text")
;;        CrimsonText-Bold.ttf
;;        SourceSerif4-Regular.otf   (family "Source Serif 4")
;;        Oswald.ttf                 (family "Oswald", variable weight)
;;        two.ttc                    (families "Pacifico" and "Bangers")
;;   PLT_ADD_FONT_GUI = set to also check with the GUI library loaded

(define dir (or (getenv "PLT_ADD_FONT_DIR")
                (error "PLT_ADD_FONT_DIR is not set")))
(define gui? (getenv "PLT_ADD_FONT_GUI"))

(define probe "Efficient Extraction 0123456789")
(define bogus "no such family zz81")

(define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))

(define (width fam #:weight [weight 'normal] #:dc [dc dc])
  (define-values (w h d a)
    (send dc get-text-extent probe
          (make-font #:face fam #:size 64 #:weight weight #:size-in-pixels? #t)
          #t))
  w)

(define (pixels fam #:weight [weight 'normal])
  (define bm (make-bitmap 900 120))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-background "white")
  (send dc clear)
  (send dc set-smoothing 'smoothed)
  (send dc set-font (make-font #:face fam #:size 60 #:weight weight #:size-in-pixels? #t))
  (send dc draw-text probe 5 5)
  (define bstr (make-bytes (* 4 900 120)))
  (send bm get-argb-pixels 0 0 900 120 bstr)
  bstr)

(define (resolves? fam #:dc [dc dc])
  (not (= (width fam #:dc dc) (width bogus #:dc dc))))
(define (listed? fam)
  (and (member fam (get-face-list)) #t))

(define (font-file name) (build-path dir name))

(define all-families
  '("Lobster" "Crimson Text" "Source Serif 4" "Oswald" "Pacifico" "Bangers"))

(for ([fam (in-list all-families)])
  (check-false (resolves? fam) (format "precondition: ~a is not installed" fam))
  (check-false (listed? fam) (format "precondition: ~a is not listed" fam)))

;; ----------------------------------------
;; GUI library, loaded before any file is added

(define gui-dc #f)
(define control-font-width #f)
(define (control-width)
  (define-values (w h d a)
    (send dc get-text-extent probe (dynamic-require 'racket/gui/base 'normal-control-font) #t))
  w)
(when gui?
  (define frame% (dynamic-require 'racket/gui/base 'frame%))
  (define canvas% (dynamic-require 'racket/gui/base 'canvas%))
  (define f (new frame% [label "add-font-file"] [width 200] [height 100]))
  (define c (new canvas% [parent f]))
  (set! gui-dc (send c get-dc))
  (set! control-font-width (control-width))
  (check-false (resolves? "Lobster" #:dc gui-dc) "precondition: canvas dc"))

;; pict keeps a dc for measuring text
(define pict-text (dynamic-require 'pict 'text))
(define pict-width (dynamic-require 'pict 'pict-width))
(define (pict-text-width fam)
  (pict-width (pict-text probe fam 40)))
(check-equal? (pict-text-width "Lobster") (pict-text-width bogus)
              "precondition: pict text")

;; ----------------------------------------
;; A relative path, with spaces and non-ASCII characters

(let* ([tmp (make-temporary-file "addfont~a" 'directory)]
       [sub (build-path tmp "dir with spaces")]
       [name "fönt 中.ttf"])
  (make-directory sub)
  (copy-file (font-file "Lobster-Regular.ttf") (build-path sub name))
  (parameterize ([current-directory tmp])
    (add-font-file! (build-path "dir with spaces" name)))
  (check-true (resolves? "Lobster") "relative path with spaces and non-ASCII characters")
  (check-true (listed? "Lobster"))
  ;; the same file by a different spelling of its path
  (check-pred void? (add-font-file! (build-path sub 'up "dir with spaces" name)))
  ;; the same font from a different file
  (check-pred void? (add-font-file! (font-file "Lobster-Regular.ttf")))
  (check-true (resolves? "Lobster") "same font added from a second file"))

(check-not-equal? (pict-text-width "Lobster") (pict-text-width bogus)
                  "pict text uses the added font")

;; ----------------------------------------
;; OpenType with CFF outlines

(add-font-file! (font-file "SourceSerif4-Regular.otf"))
(check-true (resolves? "Source Serif 4") ".otf resolves")
(check-true (listed? "Source Serif 4") ".otf is listed")
(check-false (equal? (pixels "Source Serif 4") (pixels bogus)) ".otf draws")
(check-true (resolves? "Lobster") "earlier file still resolves")

;; ----------------------------------------
;; A collection of two fonts

(cond
  [(file-exists? (font-file "two.ttc"))
   (add-font-file! (font-file "two.ttc"))
   (check-true (resolves? "Pacifico") ".ttc: first font resolves")
   (check-true (resolves? "Bangers") ".ttc: second font resolves")
   (check-true (listed? "Pacifico") ".ttc: first font is listed")
   (check-true (listed? "Bangers") ".ttc: second font is listed")
   (check-false (equal? (pixels "Pacifico") (pixels "Bangers")) ".ttc: fonts draw differently")]
  [else (printf "skipping .ttc checks: two.ttc was not built\n")])

;; ----------------------------------------
;; A family in two files

(add-font-file! (font-file "CrimsonText-Regular.ttf"))
(check-true (resolves? "Crimson Text") "regular file resolves")
(define regular-px (pixels "Crimson Text"))
(define bold-px-before (pixels "Crimson Text" #:weight 'bold))
(add-font-file! (font-file "CrimsonText-Bold.ttf"))
(define bold-px-after (pixels "Crimson Text" #:weight 'bold))
(check-true (equal? regular-px (pixels "Crimson Text"))
            "regular is unchanged by adding the bold file")
(check-false (equal? bold-px-before bold-px-after)
             "bold uses the bold file once it is added")
(check-false (equal? regular-px bold-px-after)
             "bold differs from regular")
(check-equal? (length (filter (lambda (f) (equal? f "Crimson Text")) (get-face-list))) 1
              "family is listed once")
(printf "Crimson Text variants: ~s\n"
        (filter (lambda (f) (regexp-match? #rx"^Crimson Text" f))
                (get-face-list #:all-variants? #t)))

;; ----------------------------------------
;; A variable font

(add-font-file! (font-file "Oswald.ttf"))
(check-true (resolves? "Oswald") "variable font resolves")
(check-true (listed? "Oswald") "variable font is listed")
(printf "variable font: bold differs from regular: ~a\n"
        (not (equal? (pixels "Oswald") (pixels "Oswald" #:weight 'bold))))

;; ----------------------------------------
;; Everything at once, and nothing else changed

(for ([fam (in-list all-families)])
  (when (or (file-exists? (font-file "two.ttc"))
            (not (member fam '("Pacifico" "Bangers"))))
    (check-true (resolves? fam) (format "~a resolves at the end" fam))
    (check-true (resolves? fam #:dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
                (format "~a resolves in a new dc" fam))))

(when gui?
  (check-true (resolves? "Lobster" #:dc gui-dc) "canvas dc uses the added font")
  (check-equal? (control-width) control-font-width
                "control font measures as it did before files were added")
  (define sbm ((dynamic-require 'racket/gui/base 'make-screen-bitmap) 10 10))
  (check-true (resolves? "Lobster" #:dc (new bitmap-dc% [bitmap sbm]))
              "screen bitmap dc uses the added font"))
