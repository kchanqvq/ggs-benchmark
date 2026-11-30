(asdf:defsystem #:ggs-benchmark
  :depends-on (:ggs :alexandria)
  :serial t
  :components ((:file "run")
               (:module "trig"
                :components ((:file "problem")))
               (:module "caviar"
                :components ((:file "problem")))
               (:module "matmul"
                :components ((:file "problem")))
               (:module "flip-graph"
                :components ((:file "problem")))))
