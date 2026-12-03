#lang racket/base
;; Making a font file usable for drawing without installing it.
;;
;; A font is found through a Pango font map, and each platform's font
;; map finds fonts in its own way, so adding a file has two parts:
;;
;;  * The file is registered with the platform, once, for the current
;;    process only. Nothing is installed, and no other process sees
;;    the font.
;;
;;  * Each Pango font map is told about the file when the font map is
;;    created. A font map that already exists when a file is added is
;;    not updated in place, because that is not possible for all font
;;    maps (CoreText) and leaves stale lookups cached in others
;;    (Fontconfig with Pango 1.58). Instead, adding a file starts a
;;    new generation, and "dc.rkt" discards the font maps of an older
;;    generation.
;;
;; Windows: Pango's Win32 font map finds fonts through DirectWrite and
;; shapes text with them, but Cairo then draws through GDI. So the
;; file must be added to the font map with
;; `pango_font_map_add_font_file` *and* registered privately with GDI;
;; with only the former, GDI substitutes some other font and draws
;; that font's glyphs at the added font's glyph indices.
;;
;; Unix: `pango_font_map_add_font_file` for Pango 1.56 and later. For
;; older versions, the file is added to the current Fontconfig
;; configuration, which a font map uses when it is created.
;;
;; Mac OS: Pango's CoreText font map does not implement
;; `pango_font_map_add_font_file`, and it enumerates the available
;; fonts just once, when it is created. Registering the file with
;; CoreText at process scope makes it available to font maps that are
;; created afterward.
;;
;; Places: registration with the platform is for the whole process, so
;; the list of added files is kept for the whole process, too. Each
;; place has its own font maps, and it starts a new generation when it
;; notices that another place has added a file.
(require ffi/unsafe
         ffi/unsafe/define
         ffi/unsafe/atomic
         ffi/unsafe/global
         ffi/winapi
         (only-in ffi/file security-guard-check-file)
         "../unsafe/pango.rkt"
         "../unsafe/cairo-lib.rkt"
         (only-in "../unsafe/cairo.rkt" cairo-lock-name))

(provide add-font-file!
         (protect-out font-file-generation
                      install-font-files!))

(define (fail who path why)
  (error who "could not load font file\n  path: ~a\n  reason: ~a" path why))

;; ----------------------------------------
;; Registering a file with the platform

;; register-font-file! : symbol path -> void
;;   Raises an exception if the platform does not accept the file
;; unregister-font-file! : path -> void
;;   Needed only where a font map can reject a file that the
;;   platform accepted
(define-values (register-font-file! unregister-font-file!)
  (case (system-type)
    [(windows)
     (define-ffi-definer define-gdi (ffi-lib "gdi32.dll"))
     (define FR_PRIVATE #x10)
     (define-gdi AddFontResourceExW
       (_fun #:abi winapi _string/utf-16 _uint32 (_pointer = #f) -> _int))
     (define-gdi RemoveFontResourceExW
       (_fun #:abi winapi _string/utf-16 _uint32 (_pointer = #f) -> _bool))
     (values
      (lambda (who path)
        (unless pango_font_map_add_font_file
          (raise (exn:fail:unsupported
                  (format "~a: not supported with the available version of Pango" who)
                  (current-continuation-marks))))
        (when (zero? (AddFontResourceExW (path->string path) FR_PRIVATE))
          (fail who path "not accepted as a font by the operating system")))
      (lambda (path)
        (void (RemoveFontResourceExW (path->string path) FR_PRIVATE))))]
    [(macosx)
     (define cf-lib (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
     (define ct-lib (ffi-lib "/System/Library/Frameworks/CoreText.framework/CoreText"))
     (define-ffi-definer define-cf cf-lib)
     (define-ffi-definer define-ct ct-lib)
     (define _CFIndex _long)
     (define kCTFontManagerScopeProcess 1)
     (define-cf CFURLCreateFromFileSystemRepresentation
       (_fun (_pointer = #f) _bytes _CFIndex _stdbool -> _pointer))
     (define-cf CFRelease (_fun _pointer -> _void))
     (define-cf CFArrayGetCount (_fun _pointer -> _CFIndex))
     (define-ct CTFontManagerCreateFontDescriptorsFromURL (_fun _pointer -> _pointer))
     (define-ct CTFontManagerRegisterFontsForURL
       (_fun _pointer _int (_pointer = #f) -> _stdbool))
     (values
      (lambda (who path)
        (define bstr (path->bytes path))
        (define url (CFURLCreateFromFileSystemRepresentation bstr (bytes-length bstr) #f))
        (unless url (fail who path "could not be converted to a URL"))
        ;; Registration reports failure for a file that is already
        ;; registered, which is fine, so whether the file is a font is
        ;; determined by whether it has any font descriptors
        (define descs (CTFontManagerCreateFontDescriptorsFromURL url))
        (define font? (and descs (positive? (CFArrayGetCount descs))))
        (when descs (CFRelease descs))
        (when font?
          (void (CTFontManagerRegisterFontsForURL url kCTFontManagerScopeProcess)))
        (CFRelease url)
        (unless font?
          (fail who path "not accepted as a font by the operating system")))
      void)]
    [else
     (define-ffi-definer define-fc fontconfig-lib)
     ;; Fontconfig does not allow a configuration to be changed while
     ;; it is changed or used by another thread, which can happen with
     ;; places, so use the lock that guards Pango calls
     (define-fc FcConfigAppFontAddFile
       (_fun #:lock-name (or cairo-lock-name "pango-lock") (_pointer = #f) _path -> _bool))
     (values
      (lambda (who path)
        ;; Pango 1.56 and later needs no registration
        (unless pango_font_map_add_font_file
          (unless (FcConfigAppFontAddFile path)
            (fail who path "not accepted as a font by Fontconfig"))))
      void)]))

;; Returns #f if the font map rejects the file
(define (font-map-add-font-file! fm path)
  (cond
    [(eq? 'macosx (system-type))
     ;; a font map finds registered fonts when it is created
     #t]
    [pango_font_map_add_font_file
     (pango_font_map_add_font_file fm path)]
    [else
     ;; registered with Fontconfig, which a new font map consults
     #t]))

;; ----------------------------------------
;; Added files

;; The process-wide list of added files is a sequence of process
;; globals: the Nth added file is registered under the Nth key, as a
;; pointer to the path's length followed by its bytes. A file is added
;; by claiming the first unused key; `register-process-global` makes a
;; claim atomic across places. Nothing is ever removed.
(define (font-file-key n)
  (string->bytes/utf-8 (format "racket/draw:font-file:~a" n)))

;; This place's view of the list, as complete paths with the most
;; recent first, and the key that follows the ones it has seen
(define added-font-files '())
(define added-count 0)
(define next-key (font-file-key 0))

;; One more process global points to a count of the added files, so
;; that checking for a file added by another place is just a memory
;; read. A place that adds a file sets the count to the number of
;; files that it has seen, so the count can be briefly too low when
;; places add files at the same time, but it is never left that way;
;; see `publish-font-file!`.
(define shared-count
  (let ([p (malloc _intptr 'raw)])
    (ptr-set! p _intptr 0)
    (let ([old-p (register-process-global #"racket/draw:font-file-count" p)])
      (cond
        [old-p (free p) old-p]
        [else p]))))

;; Incremented when this place's view of the list changes
(define generation 0)

(define (path->global path)
  (define bstr (path->bytes path))
  (define len (bytes-length bstr))
  (define p (malloc (+ (ctype-sizeof _intptr) len) 'raw))
  (ptr-set! p _intptr len)
  (memcpy p (ctype-sizeof _intptr) bstr len)
  p)

(define (global->path p)
  (define len (ptr-ref p _intptr))
  (define bstr (make-bytes len))
  (memcpy bstr 0 p (ctype-sizeof _intptr) len)
  (bytes->path bstr))

;; The following functions must be called in atomic mode

(define (saw-font-file! path)
  (set! added-font-files (cons path added-font-files))
  (set! added-count (add1 added-count))
  (set! next-key (font-file-key added-count)))

;; Returns #t if another place has added a file
(define (saw-new-font-files?)
  (let loop ([any? #f])
    (define p (register-process-global next-key #f))
    (cond
      [p (saw-font-file! (global->path p))
         (loop #t)]
      [else any?])))

(define (publish-font-file! path)
  (define p (path->global path))
  (let loop ()
    (cond
      [(not (register-process-global next-key p))
       (saw-font-file! path)]
      [else
       ;; another place claimed that key first
       (saw-new-font-files?)
       (if (member path added-font-files)
           (free p)
           (loop))]))
  ;; If another place added a file at the same time, then it may have
  ;; set a larger count already; checking for more files after setting
  ;; the count ensures that the last place to set it has seen them all
  (let loop ()
    (ptr-set! shared-count _intptr added-count)
    (when (saw-new-font-files?)
      (loop))))

;; Adds each file to a font map that was just created
(define (install-font-files! fm)
  (for ([path (in-list (reverse added-font-files))])
    (font-map-add-font-file! fm path)))

;; The default font map is the one that `get-face-list` consults
(define (start-generation!)
  (set! generation (add1 generation))
  (define fm (pango_cairo_font_map_new))
  (install-font-files! fm)
  (pango_cairo_font_map_set_default fm))

;; ----------------------------------------

;; Returns a number that changes when a font file is added, in which
;; case existing font maps and anything computed with them must be
;; discarded. This is called for each text operation.
(define (font-file-generation)
  (unless (eqv? added-count (ptr-ref shared-count _intptr))
    (start-atomic)
    (when (saw-new-font-files?)
      (start-generation!))
    (end-atomic))
  generation)

(define (add-font-file! path-in)
  (define who 'add-font-file!)
  (define path (simplify-path (path->complete-path path-in)))
  (security-guard-check-file who path '(read))
  (unless (file-exists? path)
    (raise (exn:fail:filesystem
            (format "~a: file not found\n  path: ~a" who path)
            (current-continuation-marks))))
  (font-file-generation)
  (call-as-atomic
   (lambda ()
     (unless (member path added-font-files)
       (register-font-file! who path)
       ;; make sure that a font map accepts the file before telling
       ;; other places about it
       (unless (font-map-add-font-file! (pango_cairo_font_map_new) path)
         (unregister-font-file! path)
         (fail who path "not accepted as a font by Pango"))
       (publish-font-file! path)
       (start-generation!)))))
