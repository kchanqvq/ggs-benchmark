(asdf:defsystem #:ggs-benchmark
  :depends-on (:ggs :alexandria)
  :serial t
  :components ((:file "run")
               (:module "trig"
                :components ((:file "problem")))
               (:module "caviar"
                :components ((:file "problem")))))
