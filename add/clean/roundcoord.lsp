; The program rounds the values x, y, z coordinates of the point of the lines, polylines,
; circles, multiply the specified value.
; Radius, coordinates community centers also become multiple setpoint.
; This can be avoided in the drawings of the coordinates of the form 150.0989,
; do say multiple dimensions of 5 mm, which is sufficient for construction drawings.
(defun roundcoordv (num w)
  (* (atof (rtos (/ num w) 2 0)) w)
)

(defun roundcoordcv (lst w)
  (setq
    ind (car lst)
    val (cdr lst)
  )
  (if
    (or
      (eq 10 ind)
      (eq 11 ind)
      (eq 13 ind) ; 1 dim line
      (eq 14 ind) ; 2 dim line
      (eq 40 ind)
    )
    (if (listp val)
      (cons
        ind
        (mapcar '(lambda (x) (roundcoordv x w)) val)
      )
      (cons
        ind
        (roundcoordv val w)
      )
    )
    lst
  )
)

(defun c:roundcoord (/ ss w cnt inent)
  (setq
    w (getreal "\nEnter the value to which the round: ")
    ss (ssget '((0 . "LINE,LWPOLYLINE,TEXT,MTEXT,INSERT,POINT,CIRCLE,DIMENSION")))
    cnt 0
  )
  
  (while (setq innam (ssname ss cnt))
    (progn
      (setq inent (entget innam))
      (entmod (mapcar '(lambda (x) (roundcoordcv x w)) inent))
      (setq cnt (1+ cnt))
    )
  )
  (princ (strcat "\nRound " (itoa cnt) " objects."))
  (princ)
)
(princ "\ntype: \"_ROUNDCOORD\"")
(princ)
