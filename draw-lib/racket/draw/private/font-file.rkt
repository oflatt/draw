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
;;    exists and to every one that it creates afterward. Where a font
;;    map cannot be told, "dc.rkt" discards its font maps instead.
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
;; CoreText at process scope makes it available to font maps that are
;; created afterward, and there is no way to tell an existing font map
;; about it, so "dc.rkt" discards its font maps when a file is added.
(require ffi/unsafe
         ffi/winapi
         "../unsafe/pango.rkt")

(provide register-font-file!
         font-map-add-registered-font!
         font-maps-see-registered-fonts-only-when-created?)

(define font-maps-see-registered-fonts-only-when-created?
  (eq? 'macosx (system-type)))

;; A registration records a file that the platform accepted
(struct registration (path))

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

(define (register-with-core-text! who path)
  (define cf-lib (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
  (define ct-lib (ffi-lib "/System/Library/Frameworks/CoreText.framework/CoreText"))
  (define (cf name type) (get-ffi-obj name cf-lib type))
  (define (ct name type) (get-ffi-obj name ct-lib type))
  (define CFURLCreateFromFileSystemRepresentation
    (cf 'CFURLCreateFromFileSystemRepresentation (_fun _pointer _bytes _long _bool -> _pointer)))
  (define CFRelease (cf 'CFRelease (_fun _pointer -> _void)))
  (define CFArrayGetCount (cf 'CFArrayGetCount (_fun _pointer -> _long)))
  (define CTFontManagerRegisterFontsForURL
    (ct 'CTFontManagerRegisterFontsForURL (_fun _pointer _int _pointer -> _bool)))
  (define CTFontManagerCreateFontDescriptorsFromURL
    (ct 'CTFontManagerCreateFontDescriptorsFromURL (_fun _pointer -> _pointer)))
  (define bstr (path->bytes path))
  (define url (CFURLCreateFromFileSystemRepresentation #f bstr (bytes-length bstr) #f))
  (unless url (fail who path "could not be converted to a URL"))
  ;; Registration reports failure for a file that is already
  ;; registered, which is fine, so whether the file is a font is
  ;; determined by whether it has any font descriptors
  (define descs (CTFontManagerCreateFontDescriptorsFromURL url))
  (define font? (and descs (positive? (CFArrayGetCount descs))))
  (when descs (CFRelease descs))
  (when font?
    (void (CTFontManagerRegisterFontsForURL url kCTFontManagerScopeProcess #f)))
  (CFRelease url)
  (unless font?
    (fail who path "not accepted as a font by the operating system")))

;; ----------------------------------------

;; Call once per file, without interference from other threads
(define (register-font-file! who path)
  (case (system-type)
    [(windows)
     (unless pango_font_map_add_font_file (unsupported who))
     (register-with-gdi! who path)
     (registration path)]
    [(macosx)
     (register-with-core-text! who path)
     (registration path)]
    [else
     (unless pango_font_map_add_font_file
       (fontconfig-add-file! who path))
     (registration path)]))

;; Returns #f if the font map rejects the file
(define (font-map-add-registered-font! fm reg)
  (case (system-type)
    [(macosx)
     ;; a font map finds registered fonts when it is created
     #t]
    [else
     (cond
       [pango_font_map_add_font_file
        (pango_font_map_add_font_file fm (registration-path reg))]
       [else
        ;; registered with Fontconfig
        (fc-font-map-config-changed fm)
        #t])]))
