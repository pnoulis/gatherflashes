(setq TEST_DATA "/home/pnoulis/src/pnoulis/gatherflashes/flashcards-test-data.org")
(setq TEST_DATA "/home/pnoulis/src/pnoulis/study/courses/data-structures-and-programming-techniques-cpsc223-spring2022-yale/flashcards.org")

(add-to-list 'FLASHCARDDIRS "/home/pnoulis/src/pnoulis/study/courses/data-structures-and-programming-techniques-cpsc223-spring2022-yale/flashcards.org")

()

(progn
  (save-current-buffer
    (set-buffer (get-buffer-create "tmp-buffer"))
    (erase-buffer)
    (insert-file-contents-literally TEST_DATA)
    (org-mode)
    (flashcards/log
     (org-element-parse-buffer 'greater-element))))


(progn
  (save-current-buffer
    (set-buffer (get-buffer-create "tmp-buffer"))
    (erase-buffer)
    (insert-file-contents-literally TEST_DATA)
    (org-mode)
    (org-element-parse-buffer 'greater-element)
    (dolist (flashcard (flashcards/normalize-flashcard-nodes
                        (flashcards/filter-flashcard-nodes
                         (org-element-parse-buffer 'greater-element) '("c"))))
      (flashcards/log flashcard))
    )
  (let ((win (get-buffer-window "*Messages*" t)))
    (select-frame-set-input-focus (window-frame win))
    (select-window win))
  )

(flashcards/log (flashcards/get-flashcards TEST_DATA))
(flashcards/train)

(length '(""))
(flashcards/intersectsp '(1) nil)
