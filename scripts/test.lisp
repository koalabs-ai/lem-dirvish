;; sbcl --non-interactive --load <lem>/.qlot/setup.lisp --load scripts/test.lisp
(funcall (intern "QUICKLOAD" :ql) '(:lem :lem-fake-interface :rove) :silent t)
(asdf:load-asd (merge-pathnames "../lem-dirvish.asd" *load-truename*))
(asdf:load-system :lem-dirvish/tests)
(let ((passed (uiop:symbol-call :rove :run-suite :lem-dirvish/tests)))
  (format t "~&RESULT ~:[FAILED~;PASSED~]~%" passed)
  (uiop:quit (if passed 0 1)))
