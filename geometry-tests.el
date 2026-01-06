;;; geometry-tests.el --- ERT Test Suite for geometry.el

(require 'ert)

(load-file "./geometry.el")
(require 'geometry)


(ert-deftest test--geometry--point= ()
  "Tests equality of two points."

  (let*
      ((point1         (make-geometry--point :X 0 :Y 0))
       (point2         (make-geometry--point :X -1 :Y 0)))

    (should (geometry--point= point1 point1))
    (should (not (geometry--point= point1 point2)))))


(ert-deftest test--geometry--point-isnan ()
  "Tests the handling of points containing NaN values."

  (let*
      ((point1         (make-geometry--point :X 0 :Y (/ 0.0 0.0)))
       (point2         (make-geometry--point :X 0 :Y 0)))

    (should (geometry--point-isnan point1))
    (should (not (geometry--point-isnan point2)))))


(ert-deftest test--geometry--gradient ()
  "Tests the calculation of a line gradient."

  (let*
      ((start1     (make-geometry--point :X 0 :Y 0))
       (end1       (make-geometry--point :X 1 :Y 1))
       (end2       (make-geometry--point :X 0 :Y 0))
       
       (l1         (make-geometry--line :P1 start1 :P2 end1))
       (l2         (make-geometry--line :P1 start1 :P2 end2))
       
       (grad1      (geometry--gradient l1))
       (grad2      (geometry--gradient l2)))

    (should (= grad1 1))
    (should (isnan grad2))))


(ert-deftest test--geometry--y-intercept ()
  "Tests the calculation of the y-intercept of a line."

  (let*
      ((start1     (make-geometry--point :X 0 :Y 0))
       (end1       (make-geometry--point :X 1 :Y 1))
       (end2       (make-geometry--point :X 0 :Y 0))
       
       (l1         (make-geometry--line :P1 start1 :P2 end1))
       (l2         (make-geometry--line :P1 start1 :P2 end2))
       
       (c1         (geometry--y-intercept l1))
       (c2         (geometry--y-intercept l2)))

    (should (= c1 0))
    (should (isnan c2))))


(ert-deftest test--geometry--intersection-line-line ()
  "Tests the calculation of the intersection point between two lines."
  (let*
      ((start             (make-geometry--point :X 0 :Y 0))
       (end               (make-geometry--point :X 1 :Y 1))

       (start-orthog      (make-geometry--point :X 0 :Y 1))
       (end-orthog        (make-geometry--point :X 1 :Y 0))

       (start-paral       (make-geometry--point :X 1 :Y 1))
       (end-paral         (make-geometry--point :X 2 :Y 2))

       (line              (make-geometry--line :P1 start :P2 end))
       (line-orthog       (make-geometry--line :P1 start-orthog :P2 end-orthog))
       (line-paral        (make-geometry--line :P1 start-paral :P2 end-paral))
       
       (poi-orthog        (geometry--intersection-line-line line line-orthog))
       (poi-paral         (geometry--intersection-line-line line line-paral)))

    (should (geometry--point= poi-orthog (make-geometry--point
                              :X 0.5
                              :Y 0.5)))

    (should (geometry--point-isnan poi-paral))))
