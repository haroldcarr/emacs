;;; hc-pdf-to-flipbook.el --- git          -*- lexical-binding: t; -*-

;;; Commentary:

;; usage
;; StPageFlip
;; (hc-pdf-to-flipbook t "~/book.pdf" "~/website/book-js/")
;;
;; HTML/CSS only
;; (hc-pdf-to-flipbook nil "~/book.pdf" "~/website/book-css/")
;;
;; Generate and open in browser
;; (browse-url-of-file (hc-pdf-to-flipbook nil "~/book.pdf" "~/website/book-css/"))

;; emacs -Q --batch -l ~/.sync/.esync/emacs/hc-pdf-to-flipbook.el --eval '(hc-pdf-to-flipbook nil "/tmp/book.pdf" "/tmp/book-css")'


;; emacs -Q --batch \
;;     -l hc-pdf-to-flipbook.el \
;;     --eval '(hc-pdf-to-flipbook t   "/tmp/book.pdf" "/tmp/book-js")'

;; dependencies
;; nix shell nixpkgs#poppler-utils nixpkgs#imagemagick

;; generated files
;; StPageFlip (t)              HTML/CSS only (nil)
;; -------------------------   --------------------
;; index.html                  index.html
;; style.css                   style.css
;; book.js                     page-01.webp
;; page-flip.browser.js        page-02.webp
;; page-01.webp                ...
;; page-02.webp
;; ...

;; - Output directories must be empty to prevent accidental overwriting.
;; - Temporary PNG files are automatically deleted.
;; - An odd number of PDF pages produces a blank final reverse side in CSS mode.
;; - The first PDF page determines the book's aspect ratio.
;; - All generated files are hosted locally; no CDN connection is required when viewing.
;; - The CSS-only version uses animated 3D page rotation, not simulated paper curling.
;; - I have not execution-tested this implementation in Emacs or a browser.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-handlers)

;; ============================================================
;; Configuration
;; ============================================================

(defvar hc-pdf-to-flipbook-image-size 1600)

(defvar hc-pdf-to-flipbook-image-quality 85)

(defvar hc-pdf-to-flipbook-stpageflip-url
  (concat "https://cdn.jsdelivr.net/npm/page-flip@2.0.7/"
          "dist/js/page-flip.browser.js"))

;; ============================================================
;; Utilities
;; ============================================================

(defun hc-pdf-to-flipbook-write (file content)
  (with-temp-file file
    (insert content)))

(defun hc-pdf-to-flipbook-run (program &rest args)
  (with-temp-buffer
    (let ((status
           (apply #'call-process program nil t nil args)))
      (unless (equal status 0)
        (error "%s failed: %s"
               program
               (buffer-string))))))

(defun hc-pdf-to-flipbook-check-program (program)
  (unless (executable-find program)
    (error "Executable not found: %s" program)))

(defun hc-pdf-to-flipbook-check-args (javascript pdf output-dir)
  (unless (memq javascript '(nil t))
    (error "First argument must be t or nil"))
  (unless (and (file-regular-p pdf)
               (file-readable-p pdf))
    (error "Cannot read PDF: %s" pdf))
  (unless (string-equal
           (downcase (or (file-name-extension pdf) ""))
           "pdf")
    (error "Not a PDF filename: %s" pdf))
  (when (file-exists-p output-dir)
    (unless (file-directory-p output-dir)
      (error "Not a directory: %s" output-dir))
    (when (directory-files
           output-dir nil directory-files-no-dot-files-regexp)
      (error "Output directory is not empty: %s" output-dir)))
  (mapc #'hc-pdf-to-flipbook-check-program
        '("pdftoppm" "magick")))

;; ============================================================
;; PDF -> PNG
;; ============================================================

(defun hc-pdf-to-flipbook-pdf-to-png (pdf temp-dir)
  (hc-pdf-to-flipbook-run
   "pdftoppm"
   "-scale-to" (number-to-string hc-pdf-to-flipbook-image-size)
   "-png"
   pdf
   (expand-file-name "page" temp-dir))
  (or (directory-files temp-dir t "\\`page-[0-9]+\\.png\\'")
      (error "No PDF pages generated")))

;; ============================================================
;; PNG -> WebP
;; ============================================================

(defun hc-pdf-to-flipbook-page-number (file)
  (string-match "page-\\([0-9]+\\)\\.png\\'"
                (file-name-nondirectory file))
  (string-to-number (match-string 1
                                  (file-name-nondirectory file))))

(defun hc-pdf-to-flipbook-sort-pages (pages)
  (sort pages
        (lambda (a b)
          (< (hc-pdf-to-flipbook-page-number a)
             (hc-pdf-to-flipbook-page-number b)))))

(defun hc-pdf-to-flipbook-png-to-webp (png output-dir)
  (let* ((name (concat (file-name-base png) ".webp"))
         (webp (expand-file-name name output-dir)))
    (hc-pdf-to-flipbook-run
     "magick"
     png
     "-strip"
     "-quality" (number-to-string hc-pdf-to-flipbook-image-quality)
     webp)
    name))

(defun hc-pdf-to-flipbook-pngs-to-webps (pngs output-dir)
  (mapcar
   (lambda (png)
     (hc-pdf-to-flipbook-png-to-webp png output-dir))
   (hc-pdf-to-flipbook-sort-pages pngs)))

(defun hc-pdf-to-flipbook-pdf-to-webps (pdf output-dir)
  (let ((temp-dir (make-temp-file "hc-pdf-to-flipbook-" t)))
    (unwind-protect
        (hc-pdf-to-flipbook-pngs-to-webps
         (hc-pdf-to-flipbook-pdf-to-png pdf temp-dir)
         output-dir)
      (delete-directory temp-dir t))))

;; ============================================================
;; Common HTML
;; ============================================================

(defun hc-pdf-to-flipbook-html-escape (s)
  (dolist (pair '(("&" . "&amp;")
                  ("<" . "&lt;")
                  (">" . "&gt;")
                  ("\"" . "&quot;")))
    (setq s
          (replace-regexp-in-string
           (regexp-quote (car pair)) (cdr pair) s t t)))
  s)

(defun hc-pdf-to-flipbook-html (title body)
  (concat
   "<!DOCTYPE html>\n"
   "<html lang=\"en\">\n"
   "<head>\n"
   "  <meta charset=\"UTF-8\">\n"
   "  <meta name=\"viewport\" "
   "content=\"width=device-width, initial-scale=1\">\n"
   "  <title>" (hc-pdf-to-flipbook-html-escape title) "</title>\n"
   "  <link rel=\"stylesheet\" href=\"style.css\">\n"
   "</head>\n"
   "<body>\n"
   body
   "\n</body>\n"
   "</html>\n"))

(defun hc-pdf-to-flipbook-image-html (image)
  (format "<img src=\"%s\" alt=\"%s\" draggable=\"false\">\n"
          image
          (file-name-base image)))

;; ============================================================
;; StPageFlip: HTML
;; ============================================================

(defun hc-pdf-to-flipbook-js-page (image)
  (concat
   "<div class=\"page\">\n"
   (hc-pdf-to-flipbook-image-html image)
   "</div>\n"))

(defun hc-pdf-to-flipbook-js-pages (images)
  (mapconcat #'hc-pdf-to-flipbook-js-page images ""))

(defun hc-pdf-to-flipbook-js-html (title images)
  (hc-pdf-to-flipbook-html
   title
   (concat
    "<div id=\"book\">\n"
    (hc-pdf-to-flipbook-js-pages images)
    "</div>\n"
    "<div class=\"controls\">\n"
    "  <button id=\"previous\">Previous</button>\n"
    "  <button id=\"next\">Next</button>\n"
    "</div>\n"
    "<script src=\"page-flip.browser.js\"></script>\n"
    "<script src=\"book.js\"></script>\n")))

;; ============================================================
;; StPageFlip: JavaScript
;; ============================================================

(defun hc-pdf-to-flipbook-js-code (width height)
  (format
   "const book = new St.PageFlip(
    document.getElementById('book'),
    {
        width: %d,
        height: %d,
        size: 'stretch',
        minWidth: 150,
        maxWidth: 1200,
        minHeight: 150,
        maxHeight: 1800,
        showCover: true,
        usePortrait: true,
        mobileScrollSupport: false
    }
);

book.loadFromHTML(document.querySelectorAll('.page'));

document.getElementById('previous').onclick =
    () => book.flipPrev();

document.getElementById('next').onclick =
    () => book.flipNext();
"
   width height))

(defun hc-pdf-to-flipbook-js-css ()
  "body {
    margin: 0;
    padding: 10px;
    background: #eee;
    font-family: sans-serif;
}

#book {
    margin: 0 auto;
}

.page {
    background: white;
}

.page img {
    width: 100%;
    height: 100%;
    object-fit: contain;
    display: block;
}

.controls {
    text-align: center;
    margin: 20px;
}

button {
    padding: 8px 20px;
    cursor: pointer;
}
")

(defun hc-pdf-to-flipbook-js-download (output-dir)
  (url-copy-file
   hc-pdf-to-flipbook-stpageflip-url
   (expand-file-name "page-flip.browser.js" output-dir)
   t))

;; ============================================================
;; Image dimensions
;; ============================================================

(defun hc-pdf-to-flipbook-image-dimensions (image)
  (with-temp-buffer
    (unless
        (equal 0
               (call-process
                "magick" nil t nil
                "identify" "-format" "%w %h" image))
      (error "Cannot identify image: %s" image))
    (mapcar #'string-to-number
            (split-string (buffer-string)))))

;; ============================================================
;; StPageFlip: Generate files
;; ============================================================

(defun hc-pdf-to-flipbook-generate-js (title images output-dir)
  (let* ((dimensions
          (hc-pdf-to-flipbook-image-dimensions
           (expand-file-name (car images) output-dir)))
         (width (car dimensions))
         (height (cadr dimensions)))
    (hc-pdf-to-flipbook-js-download output-dir)
    (hc-pdf-to-flipbook-write
     (expand-file-name "index.html" output-dir)
     (hc-pdf-to-flipbook-js-html title images))
    (hc-pdf-to-flipbook-write
     (expand-file-name "style.css" output-dir)
     (hc-pdf-to-flipbook-js-css))
    (hc-pdf-to-flipbook-write
     (expand-file-name "book.js" output-dir)
     (hc-pdf-to-flipbook-js-code width height))))

;; ============================================================
;; HTML/CSS only: Pair images into sheets
;; ============================================================

(defun hc-pdf-to-flipbook-pair-images (images)
  (cl-loop for rest on images by #'cddr
           collect (list (car rest) (cadr rest))))

;; ============================================================
;; HTML/CSS only: Checkboxes
;; ============================================================

(defun hc-pdf-to-flipbook-css-checkbox (number)
  (format
   "<input type=\"checkbox\" id=\"p%d\" class=\"toggle\" aria-label=\"Turn sheet %d\">\n"
   number number))

(defun hc-pdf-to-flipbook-css-checkboxes (sheets)
  (cl-loop for number from 1 to (length sheets)
           concat (hc-pdf-to-flipbook-css-checkbox number)))

;; ============================================================
;; HTML/CSS only: Sheet faces
;; ============================================================

(defun hc-pdf-to-flipbook-css-face (image number side)
  (format
   (concat
    "<div class=\"face %s\">\n"
    "  <label for=\"p%d\">\n"
    "    %s"
    "  </label>\n"
    "</div>\n")
   side
   number
   (if image
       (hc-pdf-to-flipbook-image-html image)
     "")))

(defun hc-pdf-to-flipbook-css-sheet (sheet number)
  (concat
   (format "<div class=\"sheet\" id=\"s%d\">\n" number)
   (hc-pdf-to-flipbook-css-face (car sheet) number "front")
   (hc-pdf-to-flipbook-css-face (cadr sheet) number "back")
   "</div>\n"))

(defun hc-pdf-to-flipbook-css-sheets (sheets)
  (cl-loop for sheet in sheets
           for number from 1
           concat (hc-pdf-to-flipbook-css-sheet sheet number)))

;; ============================================================
;; HTML/CSS only: HTML
;; ============================================================

(defun hc-pdf-to-flipbook-css-html (title sheets)
  (hc-pdf-to-flipbook-html
   title
   (concat
    "<div class=\"flipbook\">\n"
    (hc-pdf-to-flipbook-css-checkboxes sheets)
    "<div class=\"book\">\n"
    (hc-pdf-to-flipbook-css-sheets sheets)
    "</div>\n"
    "</div>\n")))

;; ============================================================
;; HTML/CSS only: Common CSS
;; ============================================================

(defun hc-pdf-to-flipbook-css-base (width height)
  (format
   "body {
    margin: 0;
    background: #eee;
    font-family: sans-serif;
}

.flipbook {
    position: relative;
    display: flex;
    justify-content: center;
    padding-top: 20px;
}

.toggle {
    position: absolute;
    opacity: 0;
    width: 1px;
    height: 1px;
}

.book {
    position: relative;
    width: min(96vw, 1600px, calc(90vh * %f));
    aspect-ratio: %d / %d;
    perspective: 2500px;
}

.sheet {
    position: absolute;
    top: 0;
    left: 50%%;
    width: 50%%;
    height: 100%%;
    transform-origin: left center;
    transform-style: preserve-3d;
    transition: transform 0.7s ease;
}

.face {
    position: absolute;
    inset: 0;
    background: white;
    backface-visibility: hidden;
    -webkit-backface-visibility: hidden;
    overflow: hidden;
}

.front {
    transform: rotateY(0deg);
}

.back {
    transform: rotateY(180deg);
}

.face label {
    display: block;
    width: 100%%;
    height: 100%%;
    cursor: pointer;
}

.face img {
    display: block;
    width: 100%%;
    height: 100%%;
    object-fit: contain;
}

@media (prefers-reduced-motion: reduce) {
    .sheet {
        transition: none;
    }
}
"
   (/ (* 2.0 width) height)
   (* 2 width)
   height))

;; ============================================================
;; HTML/CSS only: Sheet-specific CSS
;; ============================================================

(defun hc-pdf-to-flipbook-css-sheet-rules (number total)
  (format
   "
#s%d {
    z-index: %d;
}

#p%d:checked ~ .book #s%d {
    transform: rotateY(-180deg);
    z-index: %d;
}

#p%d:focus-visible ~ .book #s%d {
    outline: 2px solid blue;
}
"
   number
   (- (1+ total) number)
   number number
   (+ total number)
   number number))

(defun hc-pdf-to-flipbook-css-all-sheet-rules (sheets)
  (let ((total (length sheets)))
    (cl-loop for number from 1 to total
             concat
             (hc-pdf-to-flipbook-css-sheet-rules number total))))

;; ============================================================
;; HTML/CSS only: Generate files
;; ============================================================

(defun hc-pdf-to-flipbook-generate-css (title images output-dir)
  (let* ((sheets (hc-pdf-to-flipbook-pair-images images))
         (dimensions
          (hc-pdf-to-flipbook-image-dimensions
           (expand-file-name (car images) output-dir)))
         (width (car dimensions))
         (height (cadr dimensions)))
    (hc-pdf-to-flipbook-write
     (expand-file-name "index.html" output-dir)
     (hc-pdf-to-flipbook-css-html title sheets))
    (hc-pdf-to-flipbook-write
     (expand-file-name "style.css" output-dir)
     (concat
      (hc-pdf-to-flipbook-css-base width height)
      (hc-pdf-to-flipbook-css-all-sheet-rules sheets)))))

;; ============================================================
;; Conversion dispatch
;; ============================================================

(defun hc-pdf-to-flipbook-generate (javascript title images output-dir)
  (if javascript
      (hc-pdf-to-flipbook-generate-js title images output-dir)
    (hc-pdf-to-flipbook-generate-css title images output-dir)))

;; ============================================================
;; Main entry point
;; ============================================================

(defun hc-pdf-to-flipbook (javascript pdf output-dir)
  "Convert PDF into a flipbook in OUTPUT-DIR.

JAVASCRIPT:
  t   - use StPageFlip.
  nil - use only HTML and CSS.

Return the pathname of the generated index.html."
  (interactive
   (list
    (y-or-n-p "Use StPageFlip (JavaScript)? ")
    (read-file-name "PDF: " nil nil t)
    (read-directory-name "Output directory: ")))
  (let* ((pdf (expand-file-name pdf))
         (output-dir (expand-file-name output-dir))
         (title (file-name-base pdf)))
    (hc-pdf-to-flipbook-check-args javascript pdf output-dir)
    (make-directory output-dir t)
    (hc-pdf-to-flipbook-generate
     javascript
     title
     (hc-pdf-to-flipbook-pdf-to-webps pdf output-dir)
     output-dir)
    (let ((index (expand-file-name "index.html" output-dir)))
      (message "Flipbook created: %s" index)
      index)))

(provide 'hc-pdf-to-flipbook)

;;; hc-pdf-to-flipbook.el ends here
