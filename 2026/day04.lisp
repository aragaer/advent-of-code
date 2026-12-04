;;; -*- mode: emacs-lisp -*-

(let ((file "input04")
      (result 0) (result2 0)
      data)
  (with-temp-buffer
    (insert-file-contents file)
    (setq data (split-string (buffer-string) "\n" t)))
  (cl-flet ((solve (bar)
              (let ((colors (cl-loop for i from 0
                                     for ch across bar
                                     unless (= ch ??)
                                     collect (cons i ch)))
                    (pattern-len 0)
                    pattern-result)
                (while (not pattern-result)
                  (incf pattern-len)
                  (let ((pattern (make-vector pattern-len nil)))
                    (catch 'collision
                      (setf pattern-result
                            (dolist (pair colors pattern-len)
                              (let ((pos (% (car pair) pattern-len))
                                    (color (cdr pair)))
                                (when-let* ((item (aref pattern pos))
                                            ((/= item color)))
                                  (throw 'collision nil))
                                (aset pattern pos color)))))))
                pattern-result)))
    (dolist (bar data)
      (incf result (solve bar)))
    (setf result2 (solve (string-join data))))
  (list result result2))
