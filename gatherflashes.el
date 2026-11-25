;; -*- lexical-binding: t; -*-

(defvar FLASHCARDDIRS '()
  "A list of directories that will be recursively searched for
flashcards")

(defun flashcards/train (tags &optional path)
  "Displays a buffer in the current window with all
flashcards found in PATHS that match TAGS.

PATHS is optional. If not provided then the value of
FLASHCARDDIRS is used.

TAGS is optional. If not provided with, ALL flashcards under
PATHS will be gathered."
  (interactive
   (list (read-string "tags (comma separated): ")))
  (let (
        (search-tags (string-split (string-trim tags) "," t))
        (training-buffer "flashcards")
        point-question point-answer)
    (flashcards/log-to-message (format "Train: %s" (list FLASHCARDDIRS search-tags)))
    (with-current-buffer (get-buffer-create training-buffer)
      (erase-buffer)
      (org-mode)
      (dolist (search-path FLASHCARDDIRS)
        (dolist (flashcard (flashcards/get-flashcards search-path search-tags))
          (setq point-question (point))
          (insert (format "%s\n" (plist-get flashcard :question)))
          (insert (format "%s\n" (plist-get flashcard :answer)))
          (dolist (attempt (plist-get flashcard :attempts))
            (insert (format "%s\n" attempt)))
          (setq point-answer (point))
          (org-shifttab)
          (org-shifttab)
          (goto-char 1)
          (switch-to-buffer training-buffer))))))


(defun flashcards/get-flashcards (FILENAME &optional TAGS)
  (with-temp-buffer
    (insert-file-contents-literally FILENAME)
    (org-mode)
    (reverse
     (flashcards/normalize-flashcard-nodes
      (flashcards/filter-flashcard-nodes
       (org-element-parse-buffer 'greater-element) TAGS)))))

(defun flashcards/get-filetags (AST)
  (split-string
   (org-element-map
       AST
       'keyword
     (lambda (keyword)
       (when (string-equal-ignore-case (org-element-property :key keyword) "FILETAGS")
         (org-element-property :value keyword)))
     ;; The values that follow are arguments to org-element-map. Check the
     ;; function documentation for details. Essentially, they stop the iteration
     ;; upon the return of a non-nil value by the mapping function.
     nil t)
   ":" t  "[[:space:]]*"))

(defun flashcards/is-flashcardp (NODE)
  "Returns true if the NODE is a flashcard"
  (when (eq (org-element-type NODE) 'headline)
    (flashcards/log (org-element-property :raw-value NODE))
    (string-equal-ignore-case (org-element-property :raw-value NODE) "answer")))

(defun flashcards/get-flashcard-nodes (AST)
  "Returns all headlines that are identified as a flashcard"
  (org-element-map AST 'headline
    (lambda (headline)
      (when (flashcards/is-flashcardp headline)
        (org-element-parent headline)))))

(defun flashcards/intersectsp (A B)
  "Returns true if an element of A is also a member of B"
  (when (and A B)
    (or (member (car A) B)
        (flashcards/intersectsp (cdr A) B))))

(defun flashcards/filter-flashcard-nodes (AST &optional FILTER_TAGS)
  "The FILTER_* arguments define conditions that each
flashcard node should meet to be included in the return set"
  (let ((flashcards (flashcards/get-flashcard-nodes AST)))
    (cond ((null FILTER_TAGS) flashcards)
          ((flashcards/intersectsp FILTER_TAGS (flashcards/get-filetags AST)) flashcards)
          (t (dolist (flashcard flashcards)
               (when (flashcards/intersectsp
                      FILTER_TAGS
                      (org-element-property :tags flashcard))
                 flashcard))))))


(defun flashcards/get-question-node (FLASHCARD)
  (buffer-substring-no-properties
   (org-element-begin FLASHCARD)
   (org-element-begin (car (org-element-contents FLASHCARD)))))

(defun flashcards/get-answer-node (FLASHCARD)
  (car (nthcdr 2 FLASHCARD)))

(defun flashcards/get-attempt-nodes (FLASHCARD)
  (cdr (nthcdr 2 FLASHCARD)))

(defun flashcards/extract-flashcard-text (FLASHCARD)
  (buffer-substring-no-properties
   (or (org-element-end (org-element-map (org-element-contents FLASHCARD) 'property-drawer #'identity nil t)) (org-element-contents-begin FLASHCARD))
   (org-element-end (org-element-map (org-element-contents FLASHCARD) 'section #'identity nil t))))

(defun flashcards/extract-contents (FLASHCARD)
  (buffer-substring-no-properties
   (org-element-begin FLASHCARD)
   (org-element-end FLASHCARD)))

(defun flashcards/normalize-flashcard-nodes (FLASHCARD_NODES)
  "The purpose of this function is to:
1. Strip unwanted data off the flashcard
2. Convert it into a plist for easy handling down the line"
  (mapcar
   (lambda (flashcard)
     (let ((question (flashcards/get-question-node flashcard))
           (answer (flashcards/get-answer-node flashcard))
           (attempts (flashcards/get-attempt-nodes flashcard)))
       (list :question question
             :answer   (flashcards/extract-contents answer)
             :attempts (mapcar #'flashcards/extract-contents attempts))))
   FLASHCARD_NODES))

(defun flashcards/log-to-message (text)
  (with-current-buffer "*Messages*"
    ;; The *Messages* buffer tends to be in read-only-mode
    ;; by default
    (setq inhibit-read-only t)
    (goto-char (point-max))
    (unless (bolp)
      (insert "\n"))
    (insert "(flashcards)-> " text)
    (goto-char (point-max))))

(defun flashcards/log (text)
  (with-current-buffer "*Messages*"
    ;; The *Messages* buffer tends to be in read-only-mode
    ;; by default
    (setq inhibit-read-only t)
    (erase-buffer)
    (insert (pp-to-string text))
    (goto-char (point-max))))
