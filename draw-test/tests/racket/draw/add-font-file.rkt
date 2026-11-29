#lang racket/base
(require racket/class
         racket/draw
         racket/file
         racket/place
         rackunit
         syntax/location)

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

(define probe "Efficient Extraction 0123456789")
(define bogus "no such family zz81")

(define (width dc fam #:size [size 64])
  (define-values (w h d a)
    (send dc get-text-extent probe
          (make-font #:face fam #:size size #:size-in-pixels? #t)
          #t))
  w)

;; Draws `probe` with `font` and returns the bitmap and its pixels
(define (render font #:scale [scale 1.0] #:smoothing [smoothing 'smoothed])
  (define bm (make-bitmap 900 120))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-background "white")
  (send dc clear)
  (send dc set-smoothing smoothing)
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

;; A place that started before a file was added sees its fonts, and a
;; place can add a file that another place has added already
(module in-place racket/base
  (require racket/class
           racket/draw
           racket/place)
  (provide go)
  (define (go ch)
    (define family (place-channel-get ch))
    (define bogus (place-channel-get ch))
    (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
    (define (width fam)
      (define-values (w h d a)
        (send dc get-text-extent "Efficient Extraction"
              (make-font #:face fam #:size 64 #:size-in-pixels? #t)
              #t))
      w)
    ;; measure before the file is added, so that this place has font
    ;; maps and caches to discard
    (place-channel-put ch (= (width family) (width bogus)))
    (define file (place-channel-get ch))
    (place-channel-put ch (list (not (= (width family) (width bogus)))
                                (and (member family (get-face-list)) #t)
                                (void? (add-font-file! file))))))

;; ----------------------------------------
;; Errors, which need no font

(check-exn exn:fail:filesystem?
           (lambda ()
             (add-font-file! (build-path (find-system-path 'temp-dir) "no-such-font-zz81.ttf")))
           "missing file")

(check-exn exn:fail:contract?
           (lambda () (add-font-file! 'not-a-path))
           "not a path")

(let ([not-a-font (make-temporary-file "notafont~a.ttf")])
  (call-with-output-file not-a-font #:exists 'truncate
    (lambda (o) (write-string "this is not a font\n" o)))
  (check-exn (lambda (exn) (and (exn:fail? exn)
                                (not (exn:fail:filesystem? exn))))
             (lambda () (add-font-file! not-a-font))
             "file that is not a font")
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

   (define pl (dynamic-place (quote-module-path in-place) 'go))
   (place-channel-put pl family)
   (place-channel-put pl bogus)
   (check-equal? (sync/timeout 120 pl) #t
                 "precondition, other place: font is not installed")

   (check-equal? w-before w-bogus
                 "precondition: font is not installed (measures like a missing family)")
   (check-false (member family (get-face-list))
                "precondition: font is not listed")

   (check-pred void? (add-font-file! file))
   (check-pred void? (add-font-file! file)
               "adding the same file again is allowed")

   (define w-after (width dc family))
   (printf "width before ~a, after ~a, missing family ~a\n" w-before w-after w-bogus)
   (check-not-equal? w-after (width dc bogus)
                     "same dc: family now measures differently from a missing family")
   (check-not-equal? plain-w-before (plain-width dc)
                     "same dc: cached sizes for uncombined text are not reused")
   (check-not-equal? (width dc family #:size 37) (width dc bogus #:size 37)
                     "same dc: a size that was never measured resolves, too")
   (check-not-false (member family (get-face-list))
                    "family is listed by get-face-list")
   (check-equal? w-bogus (width dc bogus)
                 "a missing family still measures as before")

   (define new-dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
   (check-equal? w-after (width new-dc family)
                 "new dc: family measures the same as in the old dc")

   (place-channel-put pl file)
   (check-equal? (sync/timeout 120 pl) '(#t #t #t)
                 "other place: family resolves, is listed, and the file can be added again")

   (define th-result #f)
   (thread-wait (thread (lambda () (set! th-result (width new-dc family)))))
   (check-equal? w-after th-result
                 "other thread: family measures the same")

   ;; Drawing: a font object made before the add, one made after, and
   ;; variations that use different font maps
   (define (family-font #:size [size 60] #:weight [weight 'normal] #:smoothing [smoothing 'default]
                        #:face [face family])
     (make-font #:face face #:size size #:weight weight #:smoothing smoothing
                #:size-in-pixels? #t))
   (define-values (bm-early px-early) (render early-font))
   (define-values (bm-late px-late) (render (family-font)))
   (define-values (bm-bogus2 px-bogus2) (render bogus-font))
   (define-values (bm-bold px-bold) (render (family-font #:weight 'bold)))
   (define-values (bm-bogus-bold px-bogus-bold)
     (render (family-font #:face bogus #:weight 'bold)))
   (define-values (bm-scaled px-scaled) (render (family-font #:size 40) #:scale 1.5))
   (define-values (bm-scaled-bogus px-scaled-bogus)
     (render (family-font #:face bogus #:size 40) #:scale 1.5))
   (define-values (bm-unsmoothed px-unsmoothed)
     (render (family-font #:smoothing 'unsmoothed) #:smoothing 'unsmoothed))
   (define-values (bm-unsmoothed-bogus px-unsmoothed-bogus)
     (render (family-font #:face bogus #:smoothing 'unsmoothed) #:smoothing 'unsmoothed))
   (save bm-early "2-after-font-made-before.png")
   (save bm-late "3-after-font-made-after.png")
   (save bm-bogus2 "4-missing-family.png")
   (save bm-bold "5-bold.png")
   (save bm-scaled "6-scaled-dc.png")
   (save bm-unsmoothed "7-unsmoothed.png")

   (check-true (equal? px-before px-bogus)
               "drawing before the add looked like a missing family")
   (check-false (equal? px-early px-before)
                "drawing with a font made before the add changed")
   (check-false (equal? px-early px-bogus2)
                "drawing differs from a missing family")
   (check-true (equal? px-early px-late)
               "font made before and font made after draw the same")
   ;; whether bold is synthesized for a regular-only family depends on
   ;; the platform, so don't require it to differ from regular
   (check-false (equal? px-bold px-bogus-bold)
                "bold draws with the added font")
   (check-false (equal? px-scaled px-scaled-bogus)
                "scaled dc draws with the added font")
   (check-false (equal? px-unsmoothed px-unsmoothed-bogus)
                "unsmoothed drawing uses the added font")

   ;; A recorded drawing is played back with the added font
   (define rec (new record-dc% [width 900] [height 120]))
   (send rec set-font early-font)
   (send rec draw-text probe 5 5)
   (define (play-back proc)
     (define bm (make-bitmap 900 120))
     (define dc (new bitmap-dc% [bitmap bm]))
     (send dc set-background "white")
     (send dc clear)
     (send dc set-smoothing 'smoothed)
     (proc dc)
     (define bstr (make-bytes (* 4 900 120)))
     (send bm get-argb-pixels 0 0 900 120 bstr)
     bstr)
   (check-true (equal? px-early (play-back (send rec get-recorded-procedure)))
               "record-dc% playback draws with the added font")

   ;; PDF, PostScript, and SVG output
   (define (output-with make-dc suffix)
     (define out-file (make-temporary-file (string-append "addfont~a." suffix)))
     (define dc (make-dc out-file))
     (send dc start-doc "add-font-file")
     (send dc start-page)
     (send dc set-font (make-font #:face family #:size 30))
     (send dc draw-text probe 10 10)
     (send dc end-page)
     (send dc end-doc)
     (define size (file-size out-file))
     (when out-dir
       (copy-file out-file (build-path out-dir (string-append "8-output." suffix)) #t))
     (delete-file out-file)
     size)
   (check-true (positive? (output-with (lambda (f) (new pdf-dc% [interactive #f] [output f]
                                                        [width 500] [height 120]))
                                       "pdf"))
               "pdf-dc% output is produced")
   (check-true (positive? (output-with (lambda (f) (new post-script-dc% [interactive #f] [output f]
                                                        [width 500] [height 120]))
                                       "ps"))
               "post-script-dc% output is produced")
   (check-true (positive? (output-with (lambda (f) (new svg-dc% [output f] [exists 'truncate]
                                                        [width 500] [height 120]))
                                       "svg"))
               "svg-dc% output is produced")])
