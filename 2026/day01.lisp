;;; -*- mode: emacs-lisp -*-

(let ((file "input01")
      data counters result)
  (with-temp-buffer
    (insert-file-contents file)
    (setf data (split-string (buffer-string) "\n" t)))
  (dolist (item data)
    (incf (alist-get (read item) counters 0)))
  (dolist (op (list #'> #'<))
    (push
     (->> (sort counters (lambda (a b) (funcall op (cdr a) (cdr b))))
          (take 3)
          (mapcar #'car)
          (apply #'*))
     result))
  (-> result
      last
      car
      number-to-string
      kill-new)
  result)


