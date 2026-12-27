;;;; Quick test of updated demo files
(load (merge-pathnames "simple-demo.lisp" #.(or *compile-file-truename* *load-truename* *default-pathname-defaults*)))

;; Test the quick battery test
(quick-battery-test)

;; Test the overheating test  
(quick-overheating-test)

;; Test starter failure
(quick-starter-test)