; The program rounds the values x, y, z coordinates of the point of the lines, polylines,
; circles, multiply the specified value.
; Radius, coordinates community centers also become multiple setpoint.
; This can be avoided in the drawings of the coordinates of the form 150.0989,
; do say multiple dimensions of 5 mm, which is sufficient for construction drawings.
(defun roundcoordv (num w)
  (* (atof (rtos (/ num w) 2 0)) w)
)

(defun roundcoordcv (lst w)
  (if
    (or
      (eq 10 (car lst))
      (eq 11 (car lst))
      (eq 13 (car lst)) ; 1 dim line
      (eq 14 (car lst)) ; 2 dim line
      (eq 40 (car lst))
    )
    (if (listp (cdr lst))
      (cons
        (car lst)
        (mapcar '(lambda (x) (roundcoordv x w)) (cdr lst))
      )
      (cons (car lst) (roundcoordv (cdr lst) w))
    )
    lst
  )
)

(defun c:roundcoord (/ ss w cnt inent)
  (setq
    w (getreal "\nEnter the value to which the round: ")
    ss (ssget)
    cnt 0
  )
  (while (setq inent (entget (ssname ss cnt)))
    (progn
      (entmod (mapcar '(lambda (x) (roundcoordcv x w)) inent))
      (setq cnt (1+ cnt))
    )
  )
  (princ (strcat "\nRound " (itoa cnt) " objects."))
  (princ)
)
(princ "\ntype: \"_ROUNDCOORD\"")
(princ)
