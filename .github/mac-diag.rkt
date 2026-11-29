#lang racket/base
;; Temporary diagnostics for the Mac OS path of `add-font-file!`
(require ffi/unsafe
         racket/class
         racket/draw
         racket/draw/unsafe/pango
         racket/draw/unsafe/pango-lib
         (only-in racket/draw/private/dc set-font-map-init-hook!))

(define file (path->complete-path (vector-ref (current-command-line-arguments) 0)))
(define family (vector-ref (current-command-line-arguments) 1))

(define (has? lib name)
  (and (get-ffi-obj name lib _fpointer (lambda () #f)) #t))
(for ([name '("pango_core_text_add_family_for_font_descriptors"
              "pango_font_map_changed"
              "pango_font_map_add_font_file"
              "pango_core_text_font_map_get_type")])
  (printf "symbol ~a: pango ~a, pangocairo ~a\n" name (has? pango-lib name) (has? pangocairo-lib name)))

(define (families fm)
  (map pango_font_family_get_name (pango_font_map_list_families fm)))
(define (listed? fm) (and (member family (families fm)) #t))

;; font maps that exist before the add
(define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
(send dc get-text-extent "x")
(define existing '())
(set-font-map-init-hook! (lambda (fm) (set! existing (cons fm existing))))
(define default-fm (pango_cairo_font_map_get_default))
(printf "existing racket/draw font maps: ~a\n" (length existing))
(printf "before: default map lists ~a? ~a (~a families)\n" family (listed? default-fm) (length (families default-fm)))

(define (width fam size)
  (define-values (w h d a)
    (send dc get-text-extent "Efficient Extraction 0123456789"
          (make-font #:face fam #:size size #:size-in-pixels? #t) #t))
  w)
(printf "before: width 64 ~a, bogus ~a\n" (width family 64) (width "no such family zz81" 64))

(add-font-file! file)

(printf "after: default map lists? ~a (~a families)\n" (listed? default-fm) (length (families default-fm)))
(for ([fm existing] [i (in-naturals)])
  (printf "after: existing map ~a lists? ~a\n" i (listed? fm)))
(define fresh (pango_cairo_font_map_new))
(printf "after: fresh map lists? ~a\n" (listed? fresh))
(printf "after: names like the family in fresh map: ~s\n"
        (for/list ([n (families fresh)] #:when (regexp-match? (regexp-quote (substring family 0 3)) n)) n))
(printf "after: width 64 (cached) ~a, width 51 (new) ~a, bogus 51 ~a\n"
        (width family 64) (width family 51) (width "no such family zz81" 51))
