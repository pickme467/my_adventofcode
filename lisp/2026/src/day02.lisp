(defpackage :aoc2026/day02
  (:use :cl)
  (:import-from :aoc2026/utils #:read-lines)
  (:export #:part1 #:part2))

(in-package :aoc2026/day02)

(defun part1 ()
  (let* ((program (second (input)))
         (distances (make-distance-alist))
         (result (loop for f = #\r then i
                       for i across program
                       sum (get-distance f i distances))))
    (values result (eq result 3228))))


(defun all-distances ()
  (let ((waypoints (car (input))))
    (loop with a = waypoints
          for i in a
          for n = a
            then (append (cdr n) (list (car n)))
          collecting (list i n))))

(defun make-distance-alist ()
  (let ((distances (all-distances)))
    (loop for (i d) in distances
          append (loop for j in d
                       for n = 0 then (1+ n)
                       collect (cons (list i j) (if (eq n 0) 6 n))))))

(defun get-distance (a b all)
  (cdr (assoc (list a b) all :test #'equal)))

(defun part2 ()
  (let* ((counts (count-letters))
         (result (- (+ (* 6 (cdr (assoc #\r counts)))
                       (* 6 (cdr (assoc #\o counts)))
                       (* 6 (cdr (assoc #\y counts)))
                       (* 6 (cdr (assoc #\g counts)))
                       (* 6 (cdr (assoc #\b counts)))
                       (* 6 (cdr (assoc #\v counts))))
                    6 (- (count-missing counts)))))
    (values result (eq result 5443))))

(defun count-missing (counters)
  (loop for (a . b) in counters sum (if (eq b 0) 1 0)))

(defun count-letters ()
  (let ((program (second (input))))
    (loop with counters = nil
          for i across program
          for c = (assoc i counters)
          do (if (null c)
                 (setf counters (acons i 1 counters))
                 (setf (cdr c) (1+ (cdr c))))
          finally (return (extend-missing counters)))))

(defun extend-missing (counters)
  (loop for i in (car (input)) for v = (assoc i counters)
        collect (if (null v) (cons i 0) v)))

(defun input () '((#\r #\o #\y #\g #\b #\v) "yrrvrrrrggrrvogvryryvrgryvyoroyrvrygrrooyggvgrgygooyrrgryoryovryryrrrrrggoryoryryrrvvrrogrryrrvrrrrogvgogrgrggyyyoryrrrvroyoyogvrrrrovgogyyrryorovovyrvovroryroyryryvrrvrrryvoyrgyyyrorgyvrogrvrgrvyvyvryrgyvrrygyryvgvvryyvyyvgrgogoryryrvgrogryrogorgrrrrrgoyvryvrororgvrooryrgyyvvooyyvorvrroovoggyyyvrvvyvyrrgrrgrvrvvyyyryygygrrgvrorryvrryyyrrooovgvggroryorgrrogryrvryoggvorgvyyryyygoorvooryorgryrryvrogyorrryvgvrvvyyryyygvyvoorrgvrgyyryryyrvorovryryvrrvryrryrggryvryorvrvoyogggovyvyrrryrggyyryygvvyoyorgyvrvvyrggygrrvygrggryyoyygvoyyorryrrggovoryorvgyggyyvororgoyrgyrgovoryvrorrryoygryggorvrroygyorrvrvyrgyyryygggyyryovrgryryrgorygrrygyvvogyvrgvyrgrvyyogrggrovrovrrryrvrgyrrrgrgrvryorgyyrvyyyorvogrryvvryyovogvogggogyoyryryvrgryygrrovvyrogoggrovovryvvyrygvgoogggyovyvrryogrrovroyrgyggggyryyryygvyroyrrrggryvgvyyggyvrrovyvvgyrgrvgrogvryyvvryyoryggvyroggygrgvygorvgryrrgrgrorrvoovyyoyvrrvyyoryrogroggoyyorryroyor"))
