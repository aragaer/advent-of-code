;;; -*- mode: emacs-lisp; lexical-binding:t  -*-

(let ((file "input05")
      (result 0) (result2 0)
      data)
  (with-temp-buffer
    (insert-file-contents file)
    (setq data (split-string (string-trim (buffer-string)) " " t)))
  (let ((functions (mapcar (lambda (button)
                             (pcase button
                               ((rx "[" (let num digit) "]")
                                (lambda (value) (+ (* value 10)
                                                   (string-to-number num))))
                               ((rx "[*" (let num digit) "]")
                                (lambda (value) (* value (string-to-number num))))
                               ((rx "[/" (let num digit) "]")
                                (lambda (value) (/ value (string-to-number num))))
                               ((rx "[" (let d1 digit) "->" (let d2 digit) "]")
                                (lambda (value)
                                  (string-to-number
                                   (string-replace d1 d2 (number-to-string value)))))
                               ("[oct]"
                                (lambda (value) (string-to-number (format "%o" value))))
                               ("[bksp]" (lambda (value) (/ value 10)))))
                           data))
        (values (make-hash-table)))
    (puthash 0 0 values)
    (cl-loop for iter from 1
             for frontier = '(0) then next-frontier
             while frontier
             for next-frontier = nil
             do (dolist (value frontier)
                  (dolist (func functions)
                    (let ((new (funcall func value)))
                      (unless (or (< 9999 new)
                                  (gethash new values))
                        (puthash new iter values)
                        (add-to-list 'next-frontier new))))))
    (maphash (lambda (value iter)
               (when (<= iter 3)
                 (incf result value))
               (incf result2 value))
             values))
  (list result result2))
