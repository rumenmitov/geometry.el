;;; geometry.el --- Simple geometry library.

(require 'cl-lib)

(cl-defstruct geometry--point
  "A 2D point.

X       x-coordinate.
Y       y-coordinate."

  X
  Y)


(cl-defstruct geometry--line
  "A straight line.

P1      starting point (`geometry--point').
P2      end point      (`geometry--point')."

  P1
  P2)


(cl-defstruct geometry--circle
  "A circle.

CENTER  center of the circle (`geometry-point').
RADIUS  radius of the circle."

  CENTER
  RADIUS)


(defun geometry--point= (POINT1 POINT2)
  "Checks if POINT1 and POINT2 are the same.

POINT1 and POINT2 are `geometry--point's."

  (let*
      ((x1                 (geometry--point-X POINT1))
       (y1                 (geometry--point-Y POINT1))
       (x2                 (geometry--point-X POINT2))
       (y2                 (geometry--point-Y POINT2)))

    (cl-check-type POINT1 geometry--point)
    (cl-check-type POINT2 geometry--point)
    
    (and
     (= x1 y1)
     (= x2 y2))))


(defun geometry--point-isnan (POINT)
  "Checks if POINT is NaN.

POINT is a `geometry--point'."
  
  (cl-check-type POINT geometry--point)

  (let*
      ((x                 (geometry--point-X POINT))
       (y                 (geometry--point-Y POINT)))

    (or
     (and (floatp x) (isnan x))
     (and (floatp y) (isnan y)))))


(defun geometry--gradient (LINE)
  "Returns the gradient of LINE.

LINE is a `geometry--line'."

  (cl-check-type LINE geometry--line)

  (let*
      ((p1        (geometry--line-P1 LINE))
       (p2        (geometry--line-P2 LINE))
       
       (x1        (geometry--point-X p1))
       (y1        (geometry--point-Y p1))
       (x2        (geometry--point-X p2))
       (y2        (geometry--point-Y p2))       
       
       (dx        (float (- x2 x1)))
       (dy        (float (- y2 y1))))

    (/ dx dy)))


(defun geometry--y-intercept (LINE)
  "Returns the y-intercept of LINE.

LINE is a `geometry--line'."

  (cl-check-type LINE geometry--line)

  (let*
      ((gradient       (geometry--gradient LINE))
       (point          (geometry--line-P1 LINE))
       (x              (geometry--point-X point))
       (y              (geometry--point-Y point)))

    ;; Using y = mx + c, find y-intercept, c.
    ;; Rearranging the equation: c = y - mx.

    (- y (* gradient x))))


(defun geometry--intersection-line-line (LINE1 LINE2)
  "Returns the point (`geometry--point') of intersection between
LINE1 and LINE2.

LINE1 and LINE2 are `geometry--line's."

  (cl-check-type LINE1 geometry--line)
  (cl-check-type LINE2 geometry--line)

  (let*
      ((grad1         (geometry--gradient LINE1))
       (c1            (geometry--y-intercept LINE1))
       (grad2         (geometry--gradient LINE2))
       (c2            (geometry--y-intercept LINE2))

       ;; y = mx + c, with (x, y) being the same since we look for
       ;; intersection.

       ;; So: m1 * x + c1 = m2 * x + c2
       ;; x = (c2 - c1) / (m1 - m2)

       ;; Then for y:
       ;; y = m1 * x + c1

       (x              ( / (- c2 c1) (- grad1 grad2) ))
       (y              ( + (* grad1 x) c1 )))


    (make-geometry--point
     :X x
     :Y y)))


(defun geometry--orthogonal (LINE POINT)
  "Returns a `geometry--line' orthogonal to LINE and
passing through POINT.

LINE is a `geometry--line'.

POINT is a `geometry--point'."
  

  (cl-check-type LINE geometry--line)
  (cl-check-type POINT geometry--point)

  (let*
      ((gradient            (geometry--gradient LINE))
       (orthog-gradient     (/ -1.0 gradient))
       (x                   (geometry--point-X POINT))
       (y                   (geometry--point-Y POINT)))

    ;; Using y = mx + c, find y-intercept, c.
    ;; Then our second point will be (c, 0).
    ;; Rearranging the equation: c = y - mx.

    (make-geometry--line
     :P1  POINT
     :P2  (make-geometry--point
           :X     (- y (* orthog-gradient x))
           :Y     0))))


(defun geometry--distance-point-point (POINT1 POINT2)
  "Returns the shortest distance between POINT1 and POINT2.

POINT1 and POINT2 are `geometry--point's."

  (cl-check-type POINT1 geometry--point)
  (cl-check-type POINT2 geometry--point)

  (let*
      ((x1                  (geometry--point-X POINT1))
       (y1                  (geometry--point-Y POINT1))
       (x2                  (geometry--point-X POINT2))
       (y2                  (geometry--point-Y POINT2)))

    (sqrt (+ (- (* x2 x2) (* x1 x1)) (- (* y2 y2) (* y1 y1))))))


(defun geometry--distance-line-point (LINE POINT)
  "Returns the shortest distance between LINE and POINT.

LINE is a `geometry--line'.

POINT is a `geometry--point'."

  (cl-check-type LINE geometry--line)
  (cl-check-type POINT geometry--point)

  ;; Find the projection point, and find the distance between it
  ;; and POINT.
  
  (let*
      ((projection      (geometry--orthogonal LINE POINT))
       (proj-poi        (geometry--intersection-line-line LINE projection)))

    (geometry--distance-point-point POINT proj-poi)))
     

(defun geometry--intersection-line-circle (LINE CIRCLE)
  "Returns `t' if LINE intersects CIRCLE, `nil' otherwise. 

LINE is a `geometric--line'.

CIRCLE is a `geometric--circle'."

  (cl-check-type LINE geometry--line)
  (cl-check-type CIRCLE geometry--circle)

  (let*
      ((center         (geometry--circle-CENTER CIRCLE))
       (radius         (geometry--circle-RADIUS CIRCLE))
       (distance       (geometry--distance-line-point LINE center)))

    (<= distance radius)))  


(provide 'geometry)
