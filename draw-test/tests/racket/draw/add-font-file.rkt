#lang racket/base
(require racket/class
         racket/draw
         racket/file)

;; Checks `add-font-file!` with a font that is *not* installed. The
;; font is supplied through environment variables, because a font file
;; is not part of this package:
;;
;;   PLT_ADD_FONT_FILE   = path of a font file, such as a ".ttf"
;;   PLT_ADD_FONT_FAMILY = the family name of the font in the file
;;   PLT_ADD_FONT_OUT    = optional directory for images of the result
;;
;; Without those variables, only error checking is tested.

(define file (getenv "PLT_ADD_FONT_FILE"))
(define family (getenv "PLT_ADD_FONT_FAMILY"))
(define out-dir (getenv "PLT_ADD_FONT_OUT"))

(define failures 0)
(define (check what ok?)
  (printf "~a ~a\n" (if ok? "ok    " "FAILED") what)
  (unless ok? (set! failures (add1 failures))))

(define probe "Efficient Extraction 0123456789")
(define bogus "no such family zz81")

(define (width dc fam #:size [size 64])
  (define-values (w h d a)
    (send dc get-text-extent probe
          (make-font #:face fam #:size size #:size-in-pixels? #t)
          #t))
  w)

;; Draws `probe` with `font` and returns the pixels
(define (render font #:scale [scale 1.0] #:smoothing [smoothing 'default])
  (define bm (make-bitmap 900 120))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-background "white")
  (send dc clear)
  (send dc set-smoothing (if (eq? smoothing 'default) 'smoothed smoothing))
  (send dc scale scale scale)
  (send dc set-font font)
  (send dc draw-text probe 5 5)
  (define bstr (make-bytes (* 4 900 120)))
  (send bm get-argb-pixels 0 0 900 120 bstr)
  (values bm bstr))

(define (save bm name)
  (when out-dir
    (make-directory* out-dir)
    (send bm save-file (build-path out-dir name) 'png)))

;; ----------------------------------------
;; Errors, which need no font

(check "missing file raises exn:fail:filesystem"
       (with-handlers ([exn:fail:filesystem? (lambda (exn) #t)]
                       [void (lambda (exn) #f)])
         (add-font-file! (build-path (find-system-path 'temp-dir) "no-such-font-zz81.ttf"))
         #f))

(let ([not-a-font (make-temporary-file "notafont~a.ttf")])
  (call-with-output-file not-a-font #:exists 'truncate
    (lambda (o) (write-string "this is not a font\n" o)))
  (check "non-font file raises exn:fail"
         (with-handlers ([exn:fail:filesystem? (lambda (exn) #f)]
                         [exn:fail? (lambda (exn) #t)])
           (add-font-file! not-a-font)
           #f))
  (delete-file not-a-font))

;; ----------------------------------------
;; A font that is not installed

(cond
  [(not (and file family))
   (printf "skipping font checks: PLT_ADD_FONT_FILE and PLT_ADD_FONT_FAMILY are not set\n")]
  [else
   (printf "font file: ~a\nfamily: ~a\nsystem: ~a\n" file family (system-type))

   ;; A dc that measures text before the font is added, so that font
   ;; maps and per-dc caches exist when it is added
   (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
   (define early-font (make-font #:face family #:size 60 #:size-in-pixels? #t))
   (define bogus-font (make-font #:face bogus #:size 60 #:size-in-pixels? #t))

   ;; measured without `combine?`, which uses a per-dc cache of sizes
   (define (plain-width dc)
     (define-values (w h d a) (send dc get-text-extent probe early-font))
     w)
   (define plain-w-before (plain-width dc))
   (define w-before (width dc family))
   (define w-bogus (width dc bogus))
   (define-values (bm-before px-before) (render early-font))
   (define-values (bm-bogus px-bogus) (render bogus-font))
   (save bm-before "1-before.png")

   (check "precondition: font is not installed (measures like a missing family)"
          (= w-before w-bogus))
   (check "precondition: font is not listed"
          (not (member family (get-face-list))))

   (check "add-font-file! returns void"
          (void? (add-font-file! file)))
   (check "adding the same file again is allowed"
          (void? (add-font-file! file)))

   (define w-after (width dc family))
   (printf "width before ~a, after ~a, missing family ~a\n" w-before w-after w-bogus)
   (check "same dc: family now measures differently from a missing family"
          (not (= w-after (width dc bogus))))
   (check "same dc: cached sizes for uncombined text are not reused"
          (not (= plain-w-before (plain-width dc))))
   (check "same dc: a size that was never measured resolves, too"
          (not (= (width dc family #:size 37) (width dc bogus #:size 37))))
   (check "family is listed by get-face-list"
          (and (member family (get-face-list)) #t))
   (check "a missing family still measures as before"
          (= w-bogus (width dc bogus)))

   (define new-dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
   (check "new dc: family measures the same as in the old dc"
          (= w-after (width new-dc family)))

   ;; Drawing: a font object made before the add, one made after, and
   ;; variations that use different font maps
   (define-values (bm-early px-early) (render early-font))
   (define-values (bm-late px-late)
     (render (make-font #:face family #:size 60 #:size-in-pixels? #t)))
   (define-values (bm-bogus2 px-bogus2) (render bogus-font))
   (define-values (bm-bold px-bold)
     (render (make-font #:face family #:size 60 #:weight 'bold #:size-in-pixels? #t)))
   (define-values (bm-scaled px-scaled)
     (render (make-font #:face family #:size 40 #:size-in-pixels? #t) #:scale 1.5))
   (define-values (bm-scaled-bogus px-scaled-bogus)
     (render (make-font #:face bogus #:size 40 #:size-in-pixels? #t) #:scale 1.5))
   (define-values (bm-unsmoothed px-unsmoothed)
     (render (make-font #:face family #:size 60 #:smoothing 'unsmoothed #:size-in-pixels? #t)
             #:smoothing 'unsmoothed))
   (define-values (bm-unsmoothed-bogus px-unsmoothed-bogus)
     (render (make-font #:face bogus #:size 60 #:smoothing 'unsmoothed #:size-in-pixels? #t)
             #:smoothing 'unsmoothed))
   (save bm-early "2-after-font-made-before.png")
   (save bm-late "3-after-font-made-after.png")
   (save bm-bogus2 "4-missing-family.png")
   (save bm-bold "5-bold.png")
   (save bm-scaled "6-scaled-dc.png")
   (save bm-unsmoothed "7-unsmoothed.png")

   (check "drawing before the add looked like a missing family"
          (equal? px-before px-bogus))
   (check "drawing with a font made before the add changed"
          (not (equal? px-early px-before)))
   (check "drawing differs from a missing family"
          (not (equal? px-early px-bogus2)))
   (check "font made before and font made after draw the same"
          (equal? px-early px-late))
   ;; whether bold is synthesized for a regular-only family depends on
   ;; the platform, so don't require it to differ from regular
   (check "bold draws with the added font"
          (let-values ([(bm px-bogus-bold)
                        (render (make-font #:face bogus #:size 60 #:weight 'bold #:size-in-pixels? #t))])
            (not (equal? px-bold px-bogus-bold))))
   (check "scaled dc draws with the added font"
          (not (equal? px-scaled px-scaled-bogus)))
   (check "unsmoothed drawing uses the added font"
          (not (equal? px-unsmoothed px-unsmoothed-bogus)))

   ;; PDF output should work and mention the font
   (define pdf-file (make-temporary-file "addfont~a.pdf"))
   (define pdf (new pdf-dc% [interactive #f] [output pdf-file] [width 500] [height 120]))
   (send pdf start-doc "add-font-file")
   (send pdf start-page)
   (send pdf set-font (make-font #:face family #:size 30))
   (send pdf draw-text probe 10 10)
   (send pdf end-page)
   (send pdf end-doc)
   (check "pdf-dc% output is produced"
          (positive? (file-size pdf-file)))
   (when out-dir
     (copy-file pdf-file (build-path out-dir "8-output.pdf") #t))
   (delete-file pdf-file)])

(printf "~a\n" (if (zero? failures) "all checks passed" (format "~a check(s) FAILED" failures)))
(unless (zero? failures)
  (exit 1))
