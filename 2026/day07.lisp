;;; -*- mode: emacs-lisp; lexical-binding:t  -*-

(let ((file "input07")
      result result2
      data
      (node-count 0) (node-idx (make-hash-table))
      (equation-size 900)
      all-equations)
  (with-temp-buffer
    (insert-file-contents file)
    (setq data (split-string (buffer-string) "\n" t)))
  (with-current-buffer "*advent*"
    (erase-buffer)
    (cl-flet* ((node2idx (node)
                 (or (gethash node node-idx)
                     (puthash node (1- (incf node-count)) node-idx)))
               (make-equation (components result)
                 (let ((data (make-vector equation-size 0)))
                   (dolist (component components)
                     (aset data (car component) (cdr component)))
                   (push (cons data result) all-equations)))
               (contains (equation variable)
                 (/= 0 (aref (car equation) variable)))
               (normalize (equation)
                 (let (negate args)
                   (cl-loop for arg across (car equation)
                            when (/= arg 0)
                            do (progn
                                 (when (not args)
                                   (setf negate (> 0 arg)))
                                 (push arg args)))
                   (let* ((div (* (if negate -1 1)
                                  (apply #'cl-gcd
                                         (cadr equation)
                                         (caddr equation)
                                         args)))
                          (x (/ (cadr equation) div))
                          (y (/ (caddr equation) div)))
                     (cons
                      (vconcat
                       (mapcar
                        (lambda (value) (/ value div))
                        (car equation)))
                      (list x y)))))
               (substitute (target source variable)
                 (let* ((target-c (aref (car target) variable))
                        (source-c (aref (car source) variable))
                        (lcm (cl-lcm target-c source-c))
                        (target-mul (/ lcm target-c))
                        (source-mul (/ lcm source-c))
                        (x (- (* (cadr target) target-mul)
                              (* (cadr source) source-mul)))
                        (y (- (* (caddr target) target-mul)
                              (* (caddr source) source-mul))))
                   (normalize
                    (cons
                     (vconcat
                      (cl-loop for tgt across (car target)
                               for src across (car source)
                               collect (- (* tgt target-mul) (* src source-mul))))
                     (list x y)))))
               (equation-unknowns (equation ignore)
                 (cl-loop for i from 0
                          for v across (car equation)
                          when (and (/= v ignore) (/= v 0))
                          collect i))
               (equation-size (equation)
                 (length (equation-unknowns equation node-count))))
      (dolist (record data)
        (let* ((words (string-split record))
               (what (read (car words)))
               (where (nth 2 words)))
          (cond
           ((string= "at" where)
            (make-equation `((,(node2idx what) . 1))
                           (mapcar #'string-to-number
                                   (string-split (nth 3 words) ","))))
           ((string= "between" where)
            (make-equation
             (list (cons (node2idx (read (nth 3 words))) 1)
                   (cons (node2idx (read (nth 5 words))) 1)
                   (cons (node2idx what) -2))
             '(0 0)))
           (t
            (make-equation
             (list (cons (node2idx (read (nth 4 words))) -1)
                   (cons (node2idx what) 1))
             (mapcar #'string-to-number (string-split where ",")))))))
      (dolist (node'(SHOVEL X))
        (let ((search (node2idx node))
              equations)
          (catch 'done
            (while t
              (setf equations
                    (cl-remove-if-not (lambda (equation)
                                        (contains equation search))
                                      all-equations))
              (let (to-remove option unsolvable new-equations)
                (catch 'chosen
                  (dolist (equation equations)
                    (dolist (variable (equation-unknowns equation search))
                      (unless (= variable search)
                        (setf option (cl-find-if-not
                                      (lambda (equation)
                                        (or (contains equation search)
                                            (not (contains equation variable))))
                                      all-equations))
                        (when option
                          (setf to-remove variable)
                          (throw 'chosen t))
                        (push variable unsolvable)))))
                (unless to-remove
                  (throw 'done t))
                (dolist (equation all-equations)
                  (unless (or (any (lambda (variable)
                                     (contains equation variable))
                                   unsolvable)
                              (equal equation option))
                    (cl-pushnew
                     (if (contains equation to-remove)
                         (substitute equation option to-remove)
                       equation)
                     new-equations
                     :test #'equal)))
                (setf all-equations new-equations))))
          (log "%d,%d" (cadar equations) (caddar equations)))))))
