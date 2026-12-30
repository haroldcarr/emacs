;;; hc-image-compare.el --- image-compare          -*- lexical-binding: t; -*-

;;; Commentary:


;;; Code:

;;; Compare all pairs of images in a directory using ImageMagick 7.

(require 'cl-lib)

(defvar hc-image-extensions
  '("jpg" "jpeg" "tif" "tiff" "png" "webp" "bmp" "gif" "heic" "avif" "jp2"))

(defun hc-image-file-p (file)
  "Return non-nil if FILE is a supported image file."
  (and (file-regular-p file)
       (member (downcase (or (file-name-extension file) ""))
               hc-image-extensions)))

(defun hc-image-files (directory)
  "Return all image files directly in DIRECTORY."
  (cl-remove-if-not
   #'hc-image-file-p
   (directory-files directory t nil t)))

(defun hc-image-compare-args (file1 file2)
  "Construct ImageMagick comparison arguments."
  (list "compare" "-metric" "PHASH"
        "(" file1 "-auto-orient" "-colorspace" "Gray" ")"
        "(" file2 "-auto-orient" "-colorspace" "Gray" ")"
        "null:"))

(defun hc-image-parse-score (output)
  "Extract the numerical similarity score from OUTPUT."
  (if (string-match
       "\\`[[:space:]]*\\([0-9.]+\\(?:[eE][-+]?[0-9]+\\)?\\)"
       output)
      (string-to-number (match-string 1 output))
    (error "Cannot parse ImageMagick output: %s" output)))

(defun hc-image-compare (file1 file2)
  "Return the grayscale PHASH distance between two images."
  (message "%s %s" file1 file2)
  (with-temp-buffer
    (let ((status
           (apply #'call-process "magick" nil (list t t) nil
                  (hc-image-compare-args file1 file2))))
      (unless (memq status '(0 1))
        (error "ImageMagick failed: %s" (buffer-string)))
      (hc-image-parse-score (buffer-string)))))

(defun hc-image-compare-pair (file1 file2)
  "Return a comparison record: (SCORE FILE1 FILE2)."
  (list (hc-image-compare file1 file2) file1 file2))

(defun hc-image-compare-one-to-many (file files)
  "Compare FILE against each image in FILES."
  (mapcar (apply-partially #'hc-image-compare-pair file)
          files))

(defun hc-image-compare-all (files)
  "Compare every unique pair of images in FILES."
  (cl-loop for remaining on files
           append
           (hc-image-compare-one-to-many
            (car remaining) (cdr remaining))))

(defun hc-image-sort-results (results)
  "Sort RESULTS from most to least similar."
  (sort results (lambda (a b) (< (car a) (car b)))))

(defun hc-image-insert-result (result)
  "Insert one comparison result into the current buffer."
  (pcase-let ((`(,score ,file1 ,file2) result))
    (insert (format "%12.6f  %s  <->  %s\n"
                    score
                    (file-name-nondirectory file1)
                    (file-name-nondirectory file2)))))

(defun hc-image-display-results (results)
  "Display comparison RESULTS in a separate buffer."
  (with-current-buffer (get-buffer-create "*Image Compare*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (mapc #'hc-image-insert-result results)
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

(defun hc-image-compare-directory (directory)
  "Compare all unique pairs of images in DIRECTORY."
  (interactive "DImage directory: ")
  (unless (executable-find "magick")
    (user-error "Cannot find ImageMagick executable"))
  (let* ((files (hc-image-files directory))
         (results (hc-image-compare-all files))
         (sorted (hc-image-sort-results results)))
    (hc-image-display-results sorted)
    sorted))

;; * Usage
;;
;; M-x hc-image-compare-directory
;;
;; Or programmatically:
;;
;; (hc-image-compare-directory "/path/to/photos")
;;
;; * Example output (illustrative)
;;
;;     0.000000  photo01.jpg  <->  photo01.tiff
;;     0.013200  photo02.jpg  <->  photo03.png
;;     8.392100  photo01.jpg  <->  photo04.jpg
;;
;; * Characteristics
;;
;; - Automatically handles color and black-and-white images.
;; - Normalizes orientation and converts to grayscale.
;; - Compares each unique pair exactly once.
;; - Sorts results with the most similar images first.
;; - Returns results as an Elisp list for further processing.
;; - Does not modify any image files.
;; - Does not descend into subdirectories.
;; - Does not impose an arbitrary similarity threshold.
;; - Executes synchronously.
;;
;; * Performance
;;
;; Number of comparisons = N * (N - 1) / 2
;;
;; | Images | Comparisons |
;; |--------+-------------|
;; |     10 |          45 |
;; |    100 |       4,950 |
;; |   1000 |     499,500 |
;;
;; For large collections, computing and caching each image's
;; perceptual hash once would be considerably more efficient.


(provide 'hc-image-compare)

;;; hc-image-compare.el ends here
