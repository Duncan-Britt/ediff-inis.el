;;; ediff-inis.el --- Ediff for ini files, ignoring order and comments  -*- lexical-binding: t; -*-

;; Author: Duncan Burke <dbru997@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "26.1"))
;; Keywords: convenience, files, tools
;; URL: https://github.com/duncan/ediff-inis.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This package provides `ediff-inis', an ediff-like command for
;; comparing the parameters of two ini files.  Unlike a plain
;; `ediff-files', it is agnostic of the order in which sections and
;; parameters appear, and it ignores comments.
;;
;; It works by parsing each file into sections and key/value pairs,
;; rendering both into canonically normalized buffers (sections and
;; keys sorted, comments and blank lines dropped, whitespace around
;; delimiters regularized), and then running `ediff-buffers' on the
;; result.  Two files that define the same parameters therefore
;; compare as identical, regardless of ordering, commenting, or
;; incidental whitespace.
;;
;; Usage:
;;
;;   M-x ediff-inis RET file-a RET file-b RET
;;
;; There is also `ediff-inis-buffers' for comparing two buffers that
;; contain ini content.
;;
;; Note that the ediff session operates on the normalized buffers,
;; not on the original files, so copying hunks in the ediff session
;; modifies only those temporary buffers.

;;; Code:

(require 'ediff)

(defgroup ediff-inis nil
  "Ediff for ini files, agnostic of parameter order and comments."
  :group 'ediff
  :prefix "ediff-inis-")

(defcustom ediff-inis-comment-regexp "^[ \t]*[;#]"
  "Regexp matching the start of a full-line comment."
  :type 'regexp)

(defcustom ediff-inis-delimiter-regexp "[=:]"
  "Regexp matching the delimiter between a key and its value."
  :type 'regexp)

(defcustom ediff-inis-strip-inline-comments nil
  "If non-nil, strip trailing \" ; comment\" text from values.
An inline comment is a delimiter character (\";\" or \"#\")
preceded by whitespace.  This is off by default because some ini
dialects allow those characters inside values."
  :type 'boolean)

(defcustom ediff-inis-case-fold nil
  "If non-nil, sort section and key names case-insensitively.
Original case is still preserved in the normalized buffers, so
keys differing only in case will still show as differences."
  :type 'boolean)

;;;; Parsing

(defun ediff-inis--strip-inline-comment (value)
  "Return VALUE with any trailing inline comment removed."
  (if (and ediff-inis-strip-inline-comments
           (string-match "[ \t]+[;#]" value))
      (substring value 0 (match-beginning 0))
    value))

(defun ediff-inis--parse-current-buffer ()
  "Parse ini content of the current buffer.
Return an alist of (SECTION . ENTRIES), where SECTION is a string
\(the empty string for parameters that appear before any section
header) and ENTRIES is a list of (KEY . VALUE) conses in order of
appearance.  A malformed line is kept as an entry whose KEY is
the whole line and whose VALUE is nil."
  (let ((sections '())                  ; alist (name . reversed-entries)
        (current ""))
    (push (cons current nil) sections)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (cond
           ;; Blank line or comment: ignore.
           ((string-match-p "\\`[ \t]*\\'" line))
           ((string-match-p ediff-inis-comment-regexp line))
           ;; Section header.
           ((string-match "\\`[ \t]*\\[\\([^]]*\\)\\][ \t]*\\'" line)
            (setq current (string-trim (match-string 1 line)))
            (unless (assoc current sections)
              (push (cons current nil) sections)))
           ;; key = value
           ((string-match (concat "\\`[ \t]*\\([^ \t]\\(?:[^=:]*[^ \t=:]\\)?\\)"
                                  "[ \t]*" ediff-inis-delimiter-regexp
                                  "[ \t]*\\(.*?\\)[ \t]*\\'")
                          line)
            (let ((key (match-string 1 line))
                  (value (ediff-inis--strip-inline-comment
                          (match-string 2 line))))
              (push (cons key value) (cdr (assoc current sections)))))
           ;; Anything else: keep verbatim so it is not silently dropped.
           (t
            (push (cons (string-trim line) nil)
                  (cdr (assoc current sections)))))
          (forward-line 1))))
    (mapcar (lambda (section)
              (cons (car section) (nreverse (cdr section))))
            (nreverse sections))))

;;;; Normalization

(defun ediff-inis--string-lessp (a b)
  "Compare strings A and B, honoring `ediff-inis-case-fold'."
  (if ediff-inis-case-fold
      (string-lessp (downcase a) (downcase b))
    (string-lessp a b)))

(defun ediff-inis--insert-normalized (sections)
  "Insert SECTIONS (as returned by `ediff-inis--parse-current-buffer')
into the current buffer in canonical form: sections sorted by name
\(the global section first), keys sorted within each section, one
\"key = value\" per line."
  (let ((sections (sort (copy-sequence sections)
                        (lambda (a b)
                          (cond ((string= (car a) "") t)
                                ((string= (car b) "") nil)
                                (t (ediff-inis--string-lessp
                                    (car a) (car b)))))))
        (first t))
    (dolist (section sections)
      (let ((name (car section))
            (entries (sort (copy-sequence (cdr section))
                           (lambda (a b)
                             (ediff-inis--string-lessp (car a) (car b))))))
        ;; Omit sections with no parameters (e.g. the global section
        ;; when the file starts with a header) so they cannot produce
        ;; spurious differences.
        (when entries
          (unless first (insert "\n"))
          (setq first nil)
          (unless (string= name "")
            (insert "[" name "]\n"))
          (dolist (entry entries)
            (if (cdr entry)
                (insert (car entry) " = " (cdr entry) "\n")
              (insert (car entry) "\n"))))))))

(defun ediff-inis--normalized-buffer (source name)
  "Return a new buffer containing the normalized ini content of SOURCE.
SOURCE is a file name or a buffer.  NAME is used to label the
resulting buffer."
  (let ((sections
         (if (bufferp source)
             (with-current-buffer source
               (ediff-inis--parse-current-buffer))
           (with-temp-buffer
             (insert-file-contents source)
             (ediff-inis--parse-current-buffer))))
        (buffer (generate-new-buffer (format "*ediff-inis: %s*" name))))
    (with-current-buffer buffer
      (ediff-inis--insert-normalized sections)
      (when (fboundp 'conf-mode)
        (conf-mode))
      (set-buffer-modified-p nil)
      (goto-char (point-min)))
    buffer))

;;;; Commands

;;;###autoload
(defun ediff-inis (file-a file-b &optional startup-hooks)
  "Run ediff on the parameters of ini files FILE-A and FILE-B.
Unlike `ediff-files', this comparison is agnostic of the order in
which sections and parameters appear, and comments and blank
lines are ignored.  STARTUP-HOOKS is passed to `ediff-buffers'."
  (interactive
   (let* ((file-a (read-file-name "Compare ini file A: " nil nil t))
          (file-b (read-file-name
                   (format "Compare ini file A = %s with file B: "
                           (file-name-nondirectory file-a))
                   nil nil t)))
     (list file-a file-b)))
  (ediff-buffers
   (ediff-inis--normalized-buffer file-a (file-name-nondirectory file-a))
   (ediff-inis--normalized-buffer file-b (file-name-nondirectory file-b))
   startup-hooks
   'ediff-inis))

;;;###autoload
(defun ediff-inis-buffers (buffer-a buffer-b &optional startup-hooks)
  "Run ediff on the ini parameters of BUFFER-A and BUFFER-B.
Like `ediff-inis', but the ini content comes from existing
buffers rather than files.  STARTUP-HOOKS is passed to
`ediff-buffers'."
  (interactive
   (list (read-buffer "Compare ini buffer A: " (current-buffer) t)
         (read-buffer "Compare ini buffer B: "
                      (other-buffer (current-buffer) t) t)))
  (ediff-buffers
   (ediff-inis--normalized-buffer (get-buffer buffer-a)
                                  (buffer-name (get-buffer buffer-a)))
   (ediff-inis--normalized-buffer (get-buffer buffer-b)
                                  (buffer-name (get-buffer buffer-b)))
   startup-hooks
   'ediff-inis))

(provide 'ediff-inis)
;;; ediff-inis.el ends here
