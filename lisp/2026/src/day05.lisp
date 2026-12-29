(defpackage :aoc2026/day05
  (:use :cl)
  (:export #:part1 #:part2))

(in-package :aoc2026/day05)

(defun all-sequences ()
  (let ((seq (split-sequence:split-sequence #\  (input))))
    (loop for i in seq
          append
          (loop for j in seq
                append (loop for k in seq collect (list i j k))))))


(defun compute (l)
  (destructuring-bind (a b c) l
    (parse-integer (my-step c (my-step b (my-step a "0"))))))

(defun my-step (operation value)
  (cond
    ((equal operation "[bksp]")
     (let ((backspaced (subseq value 0 (1- (length value)))))
       (if (equal backspaced "") "0" backspaced)))
    ((equal operation "[9]")
     (concatenate 'string value "9"))
    ((equal operation "[oct]")
     (let ((number (parse-integer value)))
       (write-to-string number :base 8)))
    ((equal operation "[*6]")
     (let ((number (parse-integer value)))
       (write-to-string (* number 6))))
    ((equal operation "[8]")
     (concatenate 'string value "8"))
    ((equal operation "[/2]")
     (let ((number (parse-integer value)))
       (write-to-string (floor number 2))))
    ((equal operation "[*7]")
     (let ((number (parse-integer value)))
       (write-to-string (* number 7))))
    ((equal operation "[1->9]")
     (substitute #\9 #\1 value))
    ((equal operation "[0->5]")
     (substitute #\5 #\0 value))))

(defun my-step-4-digits (operation value)
  (let ((result (my-step operation value)))
    (if (> (length result) 4)
        value
        result)))

(defun part1 ()
  (let* ((all-computations
           (loop for i in (all-sequences)
                collect (compute i)))
         (result (reduce #'+ (remove-duplicates all-computations))))
    (list result (equal result 27059))))


(defun make-sequences (&optional last-value last-operation)
  (let ((whole-sequence (split-sequence:split-sequence #\  (input))))
    (cond
      ((or (equal last-operation "[8]")
           (equal last-operation "[9]")
           (< (length last-value) 1))
       (remove "[bksp]" whole-sequence :test #'equal))
      (t whole-sequence))))


(defun part2 ()
  (labels ((generate (value accummulator &optional last-operation)
             (loop
               with acc = accummulator
               for i in (make-sequences value last-operation)
               for next-value = (my-step-4-digits i value)
               for next-value-i = (parse-integer next-value)
               do (progn
                    (if (or
                         (equal value next-value)
                         (member next-value acc :test #'equal))
                        nil
                        (setf acc
                              (remove-duplicates (append
                                                  acc
                                                  (generate next-value
                                                            (append acc (list next-value))
                                                            i))
                                                 :test #'equal))))
               finally (return acc))))
    (let ((result (loop
                    for j in (remove-duplicates
                              (loop for i in (generate "0" nil)
                                    collect (parse-integer i))
                              :test #'equal)
                    sum j)))
      (list result (equal 41879145 result)))))



(defun input ()
  "[bksp] [9] [oct] [*6] [8] [/2] [*7] [1->9] [0->5]")
