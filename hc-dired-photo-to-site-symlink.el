;;; hc-dired-photo-to-site-symlink.el --- dired-photo-to-site-symlink       -*- lexical-binding: t; -*-

;;; Commentary:

;; ------------------------------------------------------------------------------
;;
;; - Original photos remain untouched.
;; - Only explicitly selected photos are published.
;; - Original photo subdirectory hierarchy is preserved.
;; - Moving the photo drive requires changing only Z_PHOTOS_LOC
;;   and hc-photo-root, not the individual photo symlinks.
;; - Git tracks the photo selections without storing image data.
;; - rsync -L --delete mirrors the selected photos on the host.
;; - No unnecessary local copies of photos.

;; ------------------------------------------------------------------------------
;; SETUP
;;
;; cd ~/.sync/sites/haroldcarr.com/
;;
;; # assumes ./site exists
;;
;; mkdir -p Z_PHOTOS_SITE
;; ln -s /Volumes/exFAT-exter/Pictures/ Z_PHOTOS_LOC
;; ln -s ../Z_PHOTOS_SITE site/photos
;;
;; Z_PHOTOS_LOC should be outside site.
;; - Ensures that only photos in Z_PHOTOS_SITE are uploaded, not your entire Z_PHOTOS_LOC drive.
;; - Putting Z_PHOTOS_LOC inside site would cause rsync -L to upload your entire photo drive.
;;
;; ~/.sync/sites/haroldcarr.com/
;;     Z_PHOTOS_LOC -> /Volumes/exFAT-exter/Pictures/
;;     Z_PHOTOS_SITE/
;;         photo1.png -> ../Z_PHOTOS_LOC/photo1.png
;;         photo2.gif -> ../Z_PHOTOS_LOC/photo2.gif
;;     site/
;;         index.html
;;         photos -> ../Z_PHOTOS_SITE
;;
;; Ensure the external photo drive is mounted before syncing.
;; Always inspect a dry run before performing the actual sync.
;;
;; Dry run:
;; rsync -avLin --delete ./site/ user@host:/webroot/
;;
;; Real sync:
;; rsync -avLi  --delete ./site/ user@host:/webroot/
;;

;; ------------------------------------------------------------------------------
;; Usage in Dired:
;;
;; M-x hc-dired-photo-to-site-symlink
;;
;; Equivalent to:
;;
;; cd ~/.sync/sites/haroldcarr.com/
;; mkdir -p Z_PHOTOS_SITE/1976-Inside-Outside
;; ln -s \
;;   ../../Z_PHOTOS_LOC/1976-Inside-Outside/HCgroup-inside-outside_sm.jpg \
;;   Z_PHOTOS_SITE/1976-Inside-Outside/
;;
;; NOTES:
;; - Preserves arbitrarily deep subdirectory hierarchies.
;; - Uses the actual filename at Dired point.
;; - Does not overwrite existing links or files.
;; - Does not change the Dired working directory.
;; - Does not copy or modify the original photo.
;; - Assumes Z_PHOTOS_LOC symlink already exists.
;;   - The photo drive location can be changed by updating Z_PHOTOS_LOC and hc-photo-root
;;     without regenerating existing photo symlinks, provided the relative paths remain unchanged.
;; - Creates Z_PHOTOS_SITE and any necessary subdirectories if they do not already exist.
;;
;; /Volumes/exFAT-exter/Pictures/
;;                ^
;;                |
;;             symlink
;;                |
;; ~/.sync/sites/haroldcarr.com/Z_PHOTOS_LOC
;;                ^
;;                |
;; ~/.sync/sites/haroldcarr.com/Z_PHOTOS_SITE (symlinks to "../*/Z_PHOTOS_LOC/*/<filename>")
;;                ^                                                           ^ : more directories depending on original hierarchy
;;                |                                            ^ : more .. depending on original hierarchy
;;                |
;;             symlink
;;                |
;; ~/.sync/sites/haroldcarr.com/site/photos
;;

;;; Code:

(require 'dired)

(defvar hc-photo-root    "/Volumes/exFAT-exter/Pictures/" "Where photos are stored.")
(defvar hc-Z_PHOTOS_LOC  "Z_PHOTOS_LOC" "Symlink name to hc-photo-root.")

(defvar hc-site-root     "~/.sync/sites/haroldcarr.com/")
(defvar hc-Z_PHOTOS_SITE "Z_PHOTOS_SITE" "Directory name containing symlinks to Z_PHOTOS_LOC.")

(defun hc-dired-photo-to-site-symlink ()
  "Link the photo at Dired point into the website."
  (interactive)
  (hc-photo-validate-root)
  (let* ((photo    (dired-get-filename))
         (relative (hc-photo-relative-path photo))
         (link     (hc-photo-site-link relative))
         (target   (hc-photo-link-target relative link)))
    (unless (file-regular-p photo)
      (user-error "Not a regular file"))
    (hc-photo-create-link target link)
    (message "Created: %s -> %s" link target)))

(defun hc-photo-validate-root ()
  "Verify that Z_PHOTOS_LOC points to hc-photo-root."
  (let ((loc (expand-file-name hc-Z_PHOTOS_LOC hc-site-root)))
    (unless (and (file-symlink-p   loc)
                 (file-directory-p loc)
                 (file-directory-p hc-photo-root)
                 (file-equal-p loc hc-photo-root))
      (user-error "%s must point to %s" loc hc-photo-root))))

(defun hc-photo-relative-path (photo)
  "Return PHOTO's path relative to the photo root."
  (unless (file-in-directory-p photo hc-photo-root)
    (user-error "Photo is outside the photo root"))
  (file-relative-name photo hc-photo-root))

(defun hc-photo-site-link (relative-path)
  "Return the destination symlink path."
  (expand-file-name
   (concat hc-Z_PHOTOS_SITE "/" relative-path)
   hc-site-root))

(defun hc-photo-link-target (relative-path link)
  "Return the relative target for LINK."
  (file-relative-name
   (expand-file-name
    (concat hc-Z_PHOTOS_LOC "/" relative-path)
    hc-site-root)
   (file-name-directory link)))

;; Prevent creation of dangling symbolic links and overwriting existing files.
(defun hc-photo-create-link (target link)
  "Create necessary directories and symbolic link."
  (unless (file-regular-p
           (expand-file-name target (file-name-directory link)))
    (user-error "Invalid symlink target: %s" target))
  (when (or (file-exists-p link) (file-symlink-p link))
    (user-error "Destination already exists: %s" link))
  (make-directory (file-name-directory link) t)
  (make-symbolic-link target link))

(provide 'hc-dired-photo-to-site-symlink)

;;; hc-dired-photo-to-site-symlink.el ends here
