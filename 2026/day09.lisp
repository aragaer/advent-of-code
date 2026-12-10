;;; -*- mode: emacs-lisp; lexical-binding:t  -*-

(benchmark-run-compiled 1
(let ((file "input09")
      data colors width height (last-color 0) solve-pool)
  (with-temp-buffer
    (insert-file-contents file)
    (let ((split-data (split-string (buffer-string) "\n" t)))
      (setf data (vconcat (mapcar (lambda (line)
                                    (vconcat (string-to-list line)))
                                  split-data))
            height (length split-data)
            width (length (car split-data)))))
  (with-current-buffer "*advent*"
    (erase-buffer)
    (let ((parts (make-hash-table))
          (fits (make-hash-table :test #'equal))
          (costs (make-hash-table)))
      (cl-flet* ((cell-at (x y)
                   (if (and (< -1 x width)
                            (< -1 y height))
                       (aref (aref data y) x)
                     ?#))
                 (seen-from (x y)
                   (cl-loop for i from 0 to 3
                            for dx in '(0 1 0 -1)
                            for dy in '(-1 0 1 0)
                            for there = (gethash (cell-at (+ x dx) (+ y dy)) parts)
                            collect (aref there (mod (+ 2 i) 4))))
                 (color-coord (x y)
                   (+ x (* y width)))
                 (color-at (x y)
                   (when (and (< -1 x width)
                              (< -1 y height))
                     (aref colors (color-coord x y))))
                 (color-replace (new old)
                   (dotimes (i (length colors))
                     (when (eq (aref colors i) old)
                       (aset colors i new))))
                 (join-colors (x y here &optional can-be-same)
                   (let ((two-colors
                          (cl-loop for dx in '(0 1 0 -1)
                                   for dy in '(-1 0 1 0)
                                   for n in here
                                   when (eq n ?w)
                                   collect (color-at (+ x dx) (+ y dy)))))
                     '(insert (format "from %d %d in directions %s I see colors %s\n"
                                     x y here two-colors))
                     (when (and (car two-colors) (cadr two-colors))
                       '(insert (format "I join colors %c and %c\n"
                                       (+ (car two-colors) 65)
                                       (+ (cadr two-colors) 65)))
                       (unless can-be-same
                         (when (eq (car two-colors) (cadr two-colors))
                           (insert (format "short circuit on color %d\n"
                                           (car two-colors)))
                           (throw 'short-circuit nil))
                         '(insert (format "replace all instances of %c with %c\n"
                                         (+ (cadr two-colors) 65)
                                         (+ (car two-colors) 65)))
                         (color-replace (car two-colors) (cadr two-colors))))
                     (or (car two-colors) (cadr two-colors) (incf last-color))))
                 (colorize ()
                   (setf last-color 0
                         colors (make-vector (* width height) nil))
                   (cl-loop for y from 0
                            for row across data
                            do (cl-loop for x from 0
                                        for ch across row
                                        for color-u = (color-at x (1- y))
                                        for color-l = (color-at (1- x) y)
                                        when (member ch '(?| ?L))
                                        do (aset colors (color-coord x y)
                                                 (or color-u (incf last-color)))
                                        when (member ch '(?- ?7))
                                        do (aset colors (color-coord x y)
                                                 (or color-l (incf last-color)))
                                        when (= ch ?F)
                                        do (aset colors (color-coord x y)
                                                 (incf last-color))
                                        when (= ch ?J)
                                        do (progn
                                             (aset colors (color-coord x y)
                                                   (or color-u color-l
                                                       (incf last-color)))
                                             (when (and color-u color-l)
                                               (color-replace color-u color-l))))))
                 (count-free ()
                   (cl-loop for row across data
                            sum (cl-count ?. row)))
                 (fits-key (seen)
                   (concat seen))
                 (replace (ch lst)
                   (cl-loop for c in lst
                            collect (or c ch)))
                 (find-empty ()
                   (cl-loop for row across data
                            for y from 0
                            for x = (seq-position row ?.)
                            when x
                            do (cl-return (cons x y)))))
        (dolist (part '(( ?. nil . (nil nil nil nil))
                        ( ?# nil . (?# ?# ?# ?#))
                        ( ?| 2 . (?w ?# ?w ?#))
                        ( ?- 3 . (?# ?w ?# ?w))
                        ( ?F 5 . (?# ?w ?w ?#))
                        ( ?7 7 . (?# ?# ?w ?w))
                        ( ?L 11 . (?w ?w ?# ?#))
                        ( ?J 13 . (?w ?# ?# ?w))))
          (puthash (car part) (vconcat (cddr part)) parts)
          (when (cadr part)
            (puthash (car part) (cadr part) costs)
            (puthash (concat (cddr part)) (car part) fits)))
        (cl-flet* ((draw ()
                     (cl-loop for row across data
                              for y from 0
                              do (cl-loop for ch across row
                                          do (insert (string ch)))
                              do (insert " ")
                              do '(cl-loop for x from 0 to (1- width)
                                          for color = (color-at x y)
                                          do (insert (if color
                                                         (string (+ 65 color))
                                                       ".")))
                              do (insert "\n"))
                     (insert "\n"))
                   (fill-all-possible ()
                     (cl-loop with dot-count = (count-free)
                              for x = 0 then (incf x)
                              for y = 0 then (if (< x width)
                                                 y
                                               (setf x 0)
                                               (incf y))
                              while (> height y)
                              when (= (cell-at x y) ?.)
                              do (when-let* ((here (seen-from x y))
                                             ('(progn
                                                (when (or (= 2 (cl-count ?w here))
                                                          (= 2 (cl-count ?# here)))
                                                  (insert "=====\n")
                                                  (draw)
                                                  (insert "====\n"))
                                                t))
                                             (wire-count (cl-count ?w here))
                                             (wall-count (cl-count ?# here))
                                             (candidate-key
                                              (cond
                                               ((or (< 2 wire-count)
                                                    (< 2 wall-count))
                                                (throw 'short-circuit nil))
                                               ((= 2 wire-count)
                                                (replace ?# here))
                                               ((= 2 wall-count)
                                                (replace ?w here))))
                                             (key (fits-key candidate-key))
                                             (candidate (gethash key fits)))
                                   (aset colors (color-coord x y)
                                         (join-colors x y here
                                                      (= dot-count 1)))
                                   (aset (aref data y) x candidate)
                                   (decf dot-count)
                                   (if (= y 0)
                                       (decf x 2)
                                     (decf y)
                                     (decf x)))))
                   (calc-cost ()
                     (cl-loop for y from 0
                              for row across data
                              sum (cl-loop for ch across row
                                           for x from 0
                                           sum (* (gethash ch costs 0)
                                                  (+ 1 y (* 1000 x)))))))
          (colorize)
          (draw)
          (fill-all-possible)
          (draw)
          (insert (format "%d\n\n" (calc-cost)))
          (cl-labels ((step ()
                        (unless solve-pool
                          (throw 'empty-solve-pool t))
                        (let ((queued (pop solve-pool)))
                          (setf data (car queued)
                                colors (cdr queued)))
                        (fill-all-possible)
                        (erase-buffer)
                        (draw)
                        (insert (format "%d to fill\n" (count-free)))
                        (let ((empty (find-empty))
                              copy color-copy)
                          (if (not empty)
                              (calc-cost)
                            (let* ((x (car empty))
                                   (y (cdr empty))
                                   (seen (seen-from x y)))
                              (if (or (nth 1 seen)
                                      (nth 2 seen))
                                  nil
                                (aset colors (color-coord x y) (join-colors x y seen))
                                (setf copy (vconcat (mapcar #'copy-sequence data))
                                      color-copy (copy-sequence colors))
                                (let ((candidates (if (= ?# (car seen))
                                                      '(?- . ?7)
                                                    '(?L . ?|))))
                                  (aset (aref copy y) x (car candidates))
                                  (aset (aref data y) x (cdr candidates)))))
                            (push (cons copy color-copy) solve-pool)
                            (push (cons data colors) solve-pool)
                            nil))))
            (push (cons data colors) solve-pool)
            (let ((i 0)
                  timer)
              (setf timer
                    (run-with-timer
                     0.0 0.1
                     (lambda ()
                       (with-current-buffer "*advent*"
                         (catch 'short-circuit
                           (when-let* ((step-result (step)))
                             (insert (format "%d\n" step-result))
                             (cancel-timer timer)))
                         (insert (format "after step %d %d copies in pool\n"
                                         (incf i)
                                         (length solve-pool))))
                       nil)))))))))))
