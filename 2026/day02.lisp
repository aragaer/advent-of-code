;;; -*- mode: emacs-lisp -*-

(let ((file "input02")
      (pattern "roygbv")
      (result 0) (result2 0)
      data
      counters)
  (with-temp-buffer
    (insert-file-contents file)
    (setq data (string-trim (buffer-string))))
  (let* ((mapping
          (cl-loop for i from 0
                   for c across pattern
                   collect (cons c i))))
    (cl-loop for here = (alist-get (string-to-char pattern) mapping) then there
             for char across data
             for there = (alist-get char mapping)
             do (incf (alist-get char counters 0))
             do (incf result (- there here))
             unless (> there here)
               do (incf result 6)))
  (let ((bonus 6))
    (dotimes (i (length pattern))
      (let ((cnt (alist-get (aref pattern (% (- 6 i) 6)) counters 0)))
        (if (= cnt 0)
            (decf bonus)
          (incf result2 (+ bonus (* (1- cnt) 6)))
          (setf bonus 5)))))
  (list result result2))
