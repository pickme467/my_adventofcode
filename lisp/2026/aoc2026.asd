(asdf:defsystem "aoc2026"
  :description "Advent of Code 2026"
  :depends-on ("split-sequence")
  :serial t
  :components ((:module "src"
                :components
                ((:file "utils")
                 (:file "day01")
                 (:file "day02")
                 (:file "day03")
                 (:file "day04")
                 (:file "day05")))))
