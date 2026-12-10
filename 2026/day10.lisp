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
    (dolist (region data)
      (let ((seen (make-hash-table :test #'equal))
            robots shelters candidates)
        (cl-loop for y from 0
                 for row across region
                 append (cl-loop for x from 0
                                 for ch across row
                                 when (= ch ?@)
                                 do (push (cons x y) robots)
                                 when (= ch ?S)
                                 do (push (cons x y) shelters)))
        (setf robots (sort robots :key #'car)
              shelters (sort shelters :key #'car))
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
                          (unless (or (= (aref (aref region y) x) ?#)
                                      (gethash (cons x y) seen))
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
                                 collect (if (gethash (cons x y) seen)
                                             (cons x y)
                                           pos))))
                    (valuate (pt)
                      (+ (gethash pt seen)
                         (cl-loop for robot in pt
                                  maximize (gethash robot seen))))
                    (push-candidate (pt)
                      (setf candidates
                            (let (head
                                  (tail candidates)
                                  (value (valuate pt)))
                              (while (and tail (< (caar tail) value))
                                (push (pop tail) head))
                              (if (and tail (= (caar tail) value))
                                  (push pt (cdar tail))
                                (push `(,value . (,pt)) tail))
                              (while head
                                (push (pop head) tail))
                              tail)))
                    (pop-candidate ()
                      (let* ((top (pop candidates))
                             (candidate (pop (cdr top))))
                        (when (cdr top)
                          (push top candidates))
                        (cons (car top) candidate)))
                    (peek-candidate ()
                      (let ((top (car candidates)))
                        (cons (car top) (cadr top))))
                    (step ()
                      (let* ((candidate (pop-candidate))
                             (pt (cdr candidate))
                             (cost (gethash pt seen)))
                        (unless (< (valuate pt) (car candidate))
                          (dolist (d '(?L ?R ?U ?D))
                            (let* ((np (move pt d))
                                   (old-cost (gethash np seen)))
                              (when (or (not old-cost)
                                        (> old-cost (1+ cost)))
                                (puthash np (1+ cost) seen)
                                (push-candidate np))))))))
          (push-candidate robots)
          (while (not (equal (cdr (peek-candidate)) shelters))
            (step))
          (setf result (* result (apply #'+ (mapcar (lambda (robot)
                                                      (gethash robot seen))
                                                    robots)))
                result2 (* result2 (gethash (cdr (pop-candidate)) seen))))))
    (with-current-buffer "*advent*"
      (erase-buffer)
      (insert (format "%d\n%d\n" result result2)))))
