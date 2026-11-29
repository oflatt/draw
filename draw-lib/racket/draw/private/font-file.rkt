#lang racket/base
;; Making a font file usable for drawing without installing it.
;;
;; A font is found through a Pango font map, and each platform's font
;; map finds fonts in its own way, so adding a file has two parts:
;;
;;  * `register-font-file!` tells the platform about the file, once,
;;    for the current process only. Nothing is installed, and no other
;;    process sees the font.
;;
;;  * `font-map-add-registered-font!` tells one Pango font map about a
;;    registered file. "dc.rkt" applies it to every font map that
;;    exists and to every one that it creates afterward.
;;
;; Windows: Pango's Win32 font map finds fonts through DirectWrite and
;; shapes text with them, but Cairo then draws through GDI. So the
;; file must be added to the font map with
;; `pango_font_map_add_font_file` *and* registered privately with GDI;
;; with only the former, GDI substitutes some other font and draws
;; that font's glyphs at the added font's glyph indices.
;;
;; Unix: `pango_font_map_add_font_file` is the whole job for Pango
;; 1.56 and later. For older versions, the file is added to the
;; current Fontconfig configuration, and each font map is told that
;; the configuration changed.
;;
;; Mac OS: Pango's CoreText font map does not implement
;; `pango_font_map_add_font_file`, and it enumerates the available
;; fonts just once, when it is created. Registering the file with
;; CoreText at process scope makes it available to font maps created
;; later; for a font map that already exists, the hook that our Pango
;; patch adds, `pango_core_text_add_family_for_font_descriptors`, adds
;; each family in the file.
(require ffi/unsafe
         ffi/winapi
         racket/list
         "../unsafe/pango.rkt")

(provide register-font-file!
         font-map-add-registered-font!)

;; A registration is the complete path plus whatever the platform
;; needs to add the font to a font map
(struct registration (path families))

(define (fail who path why)
  (raise (exn:fail (format "~a: could not load font file\n  path: ~a\n  reason: ~a"
                           who path why)
                   (current-continuation-marks))))

(define (unsupported who)
  (raise (exn:fail:unsupported
          (format "~a: not supported with the available version of Pango" who)
          (current-continuation-marks))))

;; ----------------------------------------
;; Windows

(define FR_PRIVATE #x10)

(define (register-with-gdi! who path)
  (define AddFontResourceExW
    (get-ffi-obj 'AddFontResourceExW (ffi-lib "gdi32")
                 (_fun #:abi winapi _string/utf-16 _uint32 _pointer -> _int)))
  (when (zero? (AddFontResourceExW (path->string path) FR_PRIVATE #f))
    (fail who path "not accepted as a font by the operating system")))

;; ----------------------------------------
;; Unix, when Pango is older than 1.56

(define (fontconfig-add-file! who path)
  (define fc-lib (ffi-lib "libfontconfig" '("1" "")))
  (define FcConfigAppFontAddFile
    (get-ffi-obj 'FcConfigAppFontAddFile fc-lib (_fun _pointer _path -> _bool)))
  (unless (FcConfigAppFontAddFile #f path)
    (fail who path "not accepted as a font by Fontconfig")))

(define fc-font-map-config-changed
  (let ([proc #f])
    (lambda (fm)
      (unless proc
        (set! proc
              (with-handlers ([exn:fail? (lambda (exn) void)])
                (get-ffi-obj 'pango_fc_font_map_config_changed
                             (ffi-lib "libpangoft2-1.0" '("0" ""))
                             (_fun _pointer -> _void)
                             (lambda () void)))))
      (proc fm))))

;; ----------------------------------------
;; Mac OS

(define kCTFontManagerScopeProcess 1)
(define kCFStringEncodingUTF8 #x08000100)

;; Returns a list of `(cons family-name vector-of-font-descriptors)`
(define (register-with-core-text! who path)
  (define cf-lib (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
  (define ct-lib (ffi-lib "/System/Library/Frameworks/CoreText.framework/CoreText"))
  (define (cf name type) (get-ffi-obj name cf-lib type))
  (define (ct name type) (get-ffi-obj name ct-lib type))
  (define CFURLCreateFromFileSystemRepresentation
    (cf 'CFURLCreateFromFileSystemRepresentation (_fun _pointer _bytes _long _bool -> _pointer)))
  (define CFRelease (cf 'CFRelease (_fun _pointer -> _void)))
  (define CFArrayGetCount (cf 'CFArrayGetCount (_fun _pointer -> _long)))
  (define CFArrayGetValueAtIndex (cf 'CFArrayGetValueAtIndex (_fun _pointer _long -> _pointer)))
  (define CFStringGetMaximumSizeForEncoding
    (cf 'CFStringGetMaximumSizeForEncoding (_fun _long _uint32 -> _long)))
  (define CFStringGetLength (cf 'CFStringGetLength (_fun _pointer -> _long)))
  (define CFStringGetCString
    (cf 'CFStringGetCString (_fun _pointer _pointer _long _uint32 -> _bool)))
  (define CTFontManagerRegisterFontsForURL
    (ct 'CTFontManagerRegisterFontsForURL (_fun _pointer _int _pointer -> _bool)))
  (define CTFontManagerCreateFontDescriptorsFromURL
    (ct 'CTFontManagerCreateFontDescriptorsFromURL (_fun _pointer -> _pointer)))
  (define CTFontDescriptorCopyAttribute
    (ct 'CTFontDescriptorCopyAttribute (_fun _pointer _pointer -> _pointer)))
  (define kCTFontFamilyNameAttribute (ct 'kCTFontFamilyNameAttribute _pointer))
  (define (cfstring->string s)
    (define len (add1 (CFStringGetMaximumSizeForEncoding (CFStringGetLength s)
                                                         kCFStringEncodingUTF8)))
    (define buf (make-bytes len 0))
    (and (CFStringGetCString s buf len kCFStringEncodingUTF8)
         (bytes->string/utf-8 (car (regexp-match #rx#"^[^\0]*" buf)) #\?)))
  (define bstr (path->bytes path))
  (define url (CFURLCreateFromFileSystemRepresentation #f bstr (bytes-length bstr) #f))
  (unless url (fail who path "could not be converted to a URL"))
  ;; The result is ignored, because registration fails for a file that
  ;; is already registered, and that is fine. A file that is not a font
  ;; has no font descriptors, which is detected below.
  (void (CTFontManagerRegisterFontsForURL url kCTFontManagerScopeProcess #f))
  ;; The array and its descriptors are never released, since the
  ;; descriptors are handed to font maps for as long as the process runs
  (define descs (CTFontManagerCreateFontDescriptorsFromURL url))
  (CFRelease url)
  (unless (and descs (positive? (CFArrayGetCount descs)))
    (fail who path "not accepted as a font by the operating system"))
  (define named-descs
    (for/list ([i (in-range (CFArrayGetCount descs))])
      (define desc (CFArrayGetValueAtIndex descs i))
      (define name-ref (CTFontDescriptorCopyAttribute desc kCTFontFamilyNameAttribute))
      (define name (and name-ref (cfstring->string name-ref)))
      (when name-ref (CFRelease name-ref))
      (cons name desc)))
  (for/list ([group (in-list (group-by car (filter car named-descs)))])
    (cons (car (car group))
          (list->vector (map cdr group)))))

;; ----------------------------------------

;; Call once per file, without interference from other threads
(define (register-font-file! who path)
  (case (system-type)
    [(windows)
     (unless pango_font_map_add_font_file (unsupported who))
     (register-with-gdi! who path)
     (registration path #f)]
    [(macosx)
     (registration path (register-with-core-text! who path))]
    [else
     (unless pango_font_map_add_font_file
       (fontconfig-add-file! who path))
     (registration path #f)]))

;; Returns #f if the font map rejects the file
(define (font-map-add-registered-font! fm reg)
  (case (system-type)
    [(macosx)
     (for ([fam (in-list (registration-families reg))])
       (pango_core_text_add_family_for_font_descriptors fm
                                                        (car fam)
                                                        (vector-length (cdr fam))
                                                        (cdr fam)))
     (pango_font_map_changed fm)
     #t]
    [else
     (cond
       [pango_font_map_add_font_file
        (pango_font_map_add_font_file fm (registration-path reg))]
       [else
        ;; registered with Fontconfig
        (fc-font-map-config-changed fm)
        #t])]))
