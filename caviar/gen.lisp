(in-package :ggs-benchmark/caviar)

(defun read-problems (file)
  "Read FILE, whose lines are INDEX<TAB>EXPRESSION in Caviar's syntax."
  (let ((*package* (find-package '#:ggs-benchmark/caviar))
        (*read-eval* nil))
    (with-open-file (s file)
      (loop for line = (read-line s nil)
            while line
            collect (let ((tab (position #\Tab line)))
                      (list :name (symbolicate "CAVIAR-" (subseq line 0 tab))
                            :lhs (read-from-string line t nil :start (1+ tab))))))))

(defun write-problems (file problems)
  (with-open-file (s file :direction :output :if-exists :supersede)
    (dolist (p (remove-duplicates problems :test 'equal :key (lambda (x) (getf x :lhs))))
      (write p :stream s :pretty nil)
      (terpri s))))
