;;; -*- mode: emacs-lisp; lexical-binding:t  -*-

(benchmark-run-compiled 1
(let ((file "input10")
      (result 1)
      (result2 1)
      data)
  (with-temp-buffer
    (insert-file-contents file)
    (let ((split-data (split-string (buffer-string) "\n" nil)))
      (cl-loop for row in split-data
               with region = nil
               do (if (/= 0 (length row))
                      (push row region)
                    (push (vconcat (nreverse region)) data)
                    (setf region nil))
               finally (when region
                         (push (vconcat (nreverse region)) data))))
    (setf data (nreverse data)))
  (with-current-buffer "*advent*"
    (erase-buffer)
    (dolist (region (take 1 (drop 4 data)))
      (let (robots shelters candidates mul
            (seen (make-hash-table :test #'equal)))
        (cl-loop for y from 0
                 for row across region
                 append (cl-loop for x from 0
                                 for ch across row
                                 when (= ch ?@)
                                 do (push (cons x y) robots)
                                 when (= ch ?S)
                                 do (push (cons x y) shelters)))
        (setf robots (sort robots :key #'car)
              shelters (sort shelters :key #'car)
              mul (length robots))
        (dolist (robot robots)
          (aset (aref region (cdr robot)) (car robot) ?.))
        (dolist (shelter shelters)
          (puthash shelter 0 seen))
        (cl-loop for iter from 1
                 for frontier = shelters then next-frontier
                 while frontier
                 for next-frontier = nil
                 do (dolist (pt frontier)
                      (dolist (d '((-1 . 0) (0 . -1) (1 . 0) (0 . 1)))
                        (let ((x (+ (car pt) (car d)))
                              (y (+ (cdr pt) (cdr d))))
                          (when (and (member (aref (aref region y) x) '(?. ?S))
                                     (not (gethash (cons x y) seen)))
                            (puthash (cons x y) iter seen)
                            (push (cons x y) next-frontier))))))
        (puthash robots 0 seen)
        (cl-labels ((move (pt direction)
                      (let ((d (pcase direction
                                 (?L '(-1 . 0))
                                 (?R '(1 . 0))
                                 (?U '(0 . -1))
                                 (?D '(0 . 1)))))
                        (cl-loop for pos in pt
                                 for x = (+ (car pos) (car d))
                                 for y = (+ (cdr pos) (cdr d))
                                 collect (if (= (aref (aref region y) x) ?#)
                                             pos
                                           (cons x y)))))
                    (valuate (pt)
                      (+ (gethash pt seen 0)
                         (cl-loop for robot in pt
                                  maximize (gethash robot seen))))
                    (store-candidate (pt)
                      (setf candidates
                            (let (head
                                  (tail candidates)
                                  (value (valuate pt))
                                  (cost (gethash pt seen)))
                              (while (and tail
                                          (or (< (caar tail) value)
                                              (and (= (caar tail) value)
                                                   (> (gethash (cdar tail) seen) cost))))
                                (push (pop tail) head))
                              (push `(,value . ,pt) tail)
                              (while head
                                (push (pop head) tail))
                              tail)))
                    (step ()
                      (let* ((candidate (pop candidates))
                             (pt (cdr candidate))
                             (cost (gethash pt seen)))
                        (unless (< (valuate pt) (car candidate))
                          (dolist (d '(?L ?R ?U ?D))
                            (let ((np (move pt d)))
                              (let ((old-cost (gethash np seen)))
                                (when (or (not old-cost)
                                          (> old-cost (1+ cost)))
                                  (puthash np (1+ cost) seen)
                                  (store-candidate np)))))))))
          (setf candidates `((,(valuate robots) . ,robots)))
          (cl-loop for top = (car candidates)
                   until (equal (cdr top) shelters)
                   do (step))
          (let ((top (car candidates)))
            (unless (equal (cdr top) shelters)
              (insert "missed shelters already?\n"))
            (insert (format "reached finish at %s with cost of %d\n"
                            (cdr top) (gethash (cdr top) seen))))
          nil)))))
