#lang racket/base
(require racket/class
         racket/draw
         racket/file
         racket/list
         racket/place
         racket/runtime-path
         rackunit
         syntax/location)

;; More checks for `add-font-file!`: other kinds of font files, many
;; files added one after another, repeated adds, failed adds, and adds
;; from several threads and places at once.
;;
;; The fonts in the "add-font-file" directory were generated for
;; these tests with fontTools; see "add-font-file.rkt". To have many
;; different families without many files, `font-variant` renames the
;; family of the regular font.

(module util racket/base
  (require racket/class
           racket/draw)
  (provide probe
           bogus
           new-dc
           resolves?
           font-variant
           variant-family)

  (define probe "EFFICIENT EXTRACTION 0123456789")
  (define bogus "no such family zz81")

  (define (new-dc) (new bitmap-dc% [bitmap (make-bitmap 1 1)]))

  (define (width dc fam weight)
    (define-values (w h d a)
      (send dc get-text-extent probe
            (make-font #:face fam #:size 64 #:weight weight #:size-in-pixels? #t)
            #t))
    w)

  ;; A family that is not available measures like any other missing family
  (define (resolves? dc fam)
    (not (= (width dc fam 'normal) (width dc bogus 'normal))))

  ;; ----------------------------------------
  ;; Renaming the family of "RacketDrawTest-Regular.ttf"

  (define (variant-family n)
    (string-append "Racket Draw T" (variant-tag n)))

  (define (variant-tag n)
    (define s (number->string n))
    (string-append (make-string (- 3 (string-length s)) #\0) s))

  ;; Takes the content of the font file and returns the content of one
  ;; that has `(variant-family n)` as its family
  (define (font-variant orig-bstr n)
    (define tag (string->bytes/latin-1 (variant-tag n)))
    (define (wide bstr)
      (apply bytes-append (for/list ([b (in-bytes bstr)]) (bytes 0 b))))
    (define (rename bstr from to)
      (let* ([bstr (regexp-replace* (byte-regexp (regexp-quote from)) bstr to)]
             [bstr (regexp-replace* (byte-regexp (regexp-quote (wide from))) bstr (wide to))])
        bstr))
    (define bstr
      (bytes-copy
       (let* ([bstr (rename orig-bstr #"Racket Draw Test" (bytes-append #"Racket Draw T" tag))]
              [bstr (rename bstr #"RacketDrawTest" (bytes-append #"RacketDrawT" tag))])
         bstr)))
    (fix-checksums! bstr)
    bstr)

  (define (u32-ref bstr i) (integer-bytes->integer bstr #f #t i (+ i 4)))
  (define (u32-set! bstr i v) (integer->integer-bytes v 4 #f #t bstr i))

  ;; Sum of big-endian 32-bit words, where the content is padded with zeros
  (define (checksum bstr start len)
    (for/fold ([sum 0]) ([i (in-range start (+ start len) 4)])
      (define word
        (if (<= (+ i 4) (bytes-length bstr))
            (u32-ref bstr i)
            (u32-ref (bytes-append (subbytes bstr i) (make-bytes 4 0)) 0)))
      (bitwise-and #xFFFFFFFF (+ sum word))))

  (define (fix-checksums! bstr)
    (define num-tables (integer-bytes->integer bstr #f #t 4 6))
    (define head-start
      (for/first ([k (in-range num-tables)]
                  #:when (equal? #"head" (subbytes bstr (+ 12 (* 16 k)) (+ 16 (* 16 k)))))
        (u32-ref bstr (+ 12 (* 16 k) 8))))
    (u32-set! bstr (+ head-start 8) 0)
    (for ([k (in-range num-tables)])
      (define rec (+ 12 (* 16 k)))
      (u32-set! bstr (+ rec 4) (checksum bstr (u32-ref bstr (+ rec 8)) (u32-ref bstr (+ rec 12)))))
    (u32-set! bstr (+ head-start 8)
              (bitwise-and #xFFFFFFFF (- #xB1B0AFBA (checksum bstr 0 (bytes-length bstr)))))))

(require 'util)

;; A place measures text, waits, adds files while measuring some more,
;; and then reports which families it can use
(module in-place racket/base
  (require racket/draw
           racket/place
           (submod ".." util))
  (provide go)
  (define (go ch)
    (define dc (new-dc))
    (define files (map bytes->path (place-channel-get ch)))
    (define early-families (place-channel-get ch))
    (place-channel-put ch (for/list ([fam (in-list early-families)])
                            (resolves? dc fam)))
    (place-channel-get ch) ; wait for "go"
    (for ([file (in-list files)])
      (add-font-file! file)
      (resolves? dc bogus))
    (place-channel-put ch 'added)
    (define families (place-channel-get ch))
    (place-channel-put ch (for/list ([fam (in-list families)])
                            (and (resolves? dc fam)
                                 (resolves? (new-dc) fam)
                                 (member fam (get-face-list))
                                 #t)))))

(define-runtime-path font-dir "add-font-file")
(define regular-file (build-path font-dir "RacketDrawTest-Regular.ttf"))
(define bold-file (build-path font-dir "RacketDrawTest-Bold.ttf"))
(define cff-file (build-path font-dir "RacketDrawTestCFF-Regular.otf"))
(define collection-file (build-path font-dir "RacketDrawTest.ttc"))

(define tmp-dir (make-temporary-file "addfont~a" 'directory))
(define regular-content (file->bytes regular-file))

;; Writes a font file for variant `n` and returns its path
(define (variant-file n)
  (define path (build-path tmp-dir (format "variant~a.ttf" n)))
  (unless (file-exists? path)
    (call-with-output-file path
      (lambda (o) (write-bytes (font-variant regular-content n) o))))
  path)

(define (listed? fam)
  (and (member fam (get-face-list)) #t))

(define (pixels fam weight)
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

;; A dc that exists, and has measured, before any file is added
(define dc0 (new-dc))

(define (check-resolves fam what)
  (check-true (resolves? dc0 fam) (format "~a: ~a in the first dc" what fam))
  (check-true (resolves? (new-dc) fam) (format "~a: ~a in a new dc" what fam))
  (check-true (listed? fam) (format "~a: ~a is listed" what fam)))

(define (check-missing fam what)
  (check-false (resolves? dc0 fam) (format "~a: ~a in the first dc" what fam))
  (check-false (listed? fam) (format "~a: ~a is listed" what fam)))

;; Windows needs Pango 1.56 or later
(with-handlers ([exn:fail:unsupported?
                 (lambda (exn) (printf "skipping: ~a\n" (exn-message exn)))])

  ;; ----------------------------------------
  ;; Kinds of font files

  (for ([fam (in-list '("Racket Draw Test" "Racket Draw Test CFF"
                        "Racket Draw Test C1" "Racket Draw Test C2"))])
    (check-missing fam "before any add"))

  ;; a family in two files
  (add-font-file! regular-file)
  (check-resolves "Racket Draw Test" "regular file")
  (define regular-px (pixels "Racket Draw Test" 'normal))
  (define bold-px-before (pixels "Racket Draw Test" 'bold))
  (add-font-file! bold-file)
  (check-true (equal? regular-px (pixels "Racket Draw Test" 'normal))
              "regular is unchanged by adding the bold file")
  (define bold-px (pixels "Racket Draw Test" 'bold))
  (check-false (equal? bold-px-before bold-px)
               "bold uses the bold file once it is added")
  (check-false (equal? regular-px bold-px)
               "bold differs from regular")
  (check-equal? (length (filter (lambda (f) (equal? f "Racket Draw Test")) (get-face-list))) 1
                "a family in two files is listed once")

  ;; OpenType with CFF outlines
  (add-font-file! cff-file)
  (check-resolves "Racket Draw Test CFF" ".otf")
  (check-false (equal? (pixels "Racket Draw Test CFF" 'normal) (pixels bogus 'normal))
               ".otf draws")

  ;; a collection of two fonts
  (add-font-file! collection-file)
  (check-resolves "Racket Draw Test C1" ".ttc, first font")
  (check-resolves "Racket Draw Test C2" ".ttc, second font")
  (check-false (equal? (pixels "Racket Draw Test C1" 'normal)
                       (pixels "Racket Draw Test C2" 'normal))
               ".ttc: the two fonts draw differently")

  (define bundled-families
    '("Racket Draw Test" "Racket Draw Test CFF" "Racket Draw Test C1" "Racket Draw Test C2"))

  ;; ----------------------------------------
  ;; Many files, one after another

  (define sequence-count 12)
  (for ([n (in-range sequence-count)])
    (check-missing (variant-family n) "not yet added")
    (add-font-file! (variant-file n))
    (for ([j (in-range (add1 n))])
      (check-true (resolves? dc0 (variant-family j))
                  (format "variant ~a after adding variant ~a" j n)))
    (check-resolves (variant-family n) "just added")
    (check-false (resolves? dc0 (variant-family (add1 n)))
                 (format "variant ~a is not available after adding variant ~a" (add1 n) n)))
  (for ([fam (in-list bundled-families)])
    (check-resolves fam "after many adds"))
  (check-true (equal? bold-px (pixels "Racket Draw Test" 'bold))
              "bold draws the same after many adds")

  ;; ----------------------------------------
  ;; Repeated adds, and different ways to refer to the same file

  (for ([i (in-range 200)])
    (add-font-file! regular-file)
    (add-font-file! (variant-file (modulo i sequence-count))))
  (add-font-file! (path->string regular-file))
  (add-font-file! (build-path font-dir 'up "add-font-file" "RacketDrawTest-Regular.ttf"))
  (parameterize ([current-directory tmp-dir])
    (add-font-file! "variant0.ttf"))
  (for ([n (in-range sequence-count)])
    (check-true (resolves? dc0 (variant-family n)) "after repeated adds"))
  (check-true (equal? regular-px (pixels "Racket Draw Test" 'normal))
              "regular draws the same after repeated adds")

  ;; the same font in a file with a different name
  (let ([copy (build-path tmp-dir "fönt 中 copy.ttf")])
    (copy-file (variant-file 0) copy)
    (check-pred void? (add-font-file! copy))
    (check-true (resolves? dc0 (variant-family 0)) "same font from a second file"))

  ;; ----------------------------------------
  ;; Failed adds leave everything as it was

  (define (check-all-still-work what)
    (for ([fam (in-list (append bundled-families
                                (for/list ([n (in-range sequence-count)]) (variant-family n))))])
      (check-true (resolves? dc0 fam) (format "~a: ~a" what fam))))

  (let ([truncated (build-path tmp-dir "truncated.ttf")]
        [text (build-path tmp-dir "text.ttf")]
        [empty (build-path tmp-dir "empty.ttf")])
    (call-with-output-file truncated
      (lambda (o) (write-bytes (subbytes regular-content 0 300) o)))
    (call-with-output-file text
      (lambda (o) (write-string "this is not a font\n" o)))
    (call-with-output-file empty void)
    (for ([i (in-range 3)])
      (for ([bad (in-list (list truncated text empty))])
        (check-exn (lambda (exn) (and (exn:fail? exn) (not (exn:fail:filesystem? exn))))
                   (lambda () (add-font-file! bad))
                   (format "~a" bad)))
      (check-exn exn:fail:filesystem?
                 (lambda () (add-font-file! (build-path tmp-dir "missing.ttf"))))
      (check-exn exn:fail:filesystem?
                 (lambda () (add-font-file! tmp-dir))
                 "a directory"))
    (check-all-still-work "after failed adds")
    (check-missing (variant-family 50) "after failed adds")
    (add-font-file! (variant-file 50))
    (check-resolves (variant-family 50) "added after failed adds"))

  ;; ----------------------------------------
  ;; Threads that add files and measure at the same time

  (let* ([shared 60]
         [own '(61 62 63 64 65 66)]
         [results (make-vector (length own) #f)])
    (for ([n (in-list (cons shared own))]) (variant-file n))
    (define threads
      (for/list ([n (in-list own)]
                 [i (in-naturals)])
        (thread
         (lambda ()
           (define dc (new-dc))
           (resolves? dc (variant-family n))
           (sleep 0)
           (add-font-file! (variant-file shared))
           (resolves? dc (variant-family shared))
           (sleep 0)
           (add-font-file! (variant-file n))
           (vector-set! results i (and (resolves? dc (variant-family n))
                                       (resolves? dc (variant-family shared))))))))
    (for-each thread-wait threads)
    (check-equal? (vector->list results) (map (lambda (n) #t) own)
                  "each thread can use what it added")
    (for ([n (in-list (cons shared own))])
      (check-resolves (variant-family n) "added by a thread"))
    (check-all-still-work "after threads"))

  ;; ----------------------------------------
  ;; Places that add files at the same time

  (let* ([shared '(70 71)]
         [own '((72 73) (74 75) (76 77))]
         [all (append shared (append* own))]
         [early (list "Racket Draw Test" (variant-family 0) (variant-family 70))])
    (for ([n (in-list all)]) (variant-file n))
    (define places
      (for/list ([ns (in-list own)])
        (define pl (dynamic-place (quote-module-path in-place) 'go))
        ;; interleave the shared files with the place's own
        (place-channel-put pl (map path->bytes
                                   (map variant-file
                                        (list (first ns) (first shared) (second ns) (second shared)))))
        (place-channel-put pl early)
        pl))
    (for ([pl (in-list places)])
      (check-equal? (sync/timeout 120 pl) '(#t #t #f)
                    "a new place can use files that were added before it started"))
    (for ([pl (in-list places)]) (place-channel-put pl 'go))
    (for ([pl (in-list places)])
      (check-equal? (sync/timeout 120 pl) 'added))
    (define families (map variant-family all))
    (for ([pl (in-list places)]) (place-channel-put pl families))
    (for ([pl (in-list places)])
      (check-equal? (sync/timeout 120 pl) (map (lambda (f) #t) families)
                    "each place can use what every place added"))
    (for-each place-kill places)
    (for ([fam (in-list families)])
      (check-resolves fam "added by a place"))
    (check-all-still-work "after places"))

  ;; ----------------------------------------
  ;; A second instance of the library in this place

  (parameterize ([current-namespace (make-base-namespace)])
    (define util (quote-module-path util))
    (define other-resolves? (dynamic-require util 'resolves?))
    (define other-dc ((dynamic-require util 'new-dc)))
    (define other-add-font-file! (dynamic-require 'racket/draw 'add-font-file!))
    (check-false (eq? other-add-font-file! add-font-file!))
    (for ([fam (in-list (list "Racket Draw Test" "Racket Draw Test C2" (variant-family 77)))])
      (check-true (other-resolves? other-dc fam)
                  (format "second instance: ~a" fam)))
    (variant-file 80)
    (other-add-font-file! (variant-file 80))
    (check-true (other-resolves? other-dc (variant-family 80))
                "second instance: a file that it added"))
  (check-resolves (variant-family 80) "added by a second instance")

  ;; ----------------------------------------
  ;; Everything, at the end

  (check-all-still-work "at the end")
  (check-false (resolves? dc0 (variant-family 999)))
  (check-false (resolves? dc0 bogus)))

(delete-directory/files tmp-dir)
