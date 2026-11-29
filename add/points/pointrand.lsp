;;; Point with rand deviation 
;;; Locense: no license
;;; 2026

(defun vk_RandNum (/ modulus multiplier increment random)
  (if (not *seed*)
    (setq *seed* (getvar "DATE"))
  )
  (setq
    modulus    65536
    multiplier 25173
    increment  13849
    *seed*       (rem (+ (* multiplier *seed*) increment) modulus)
    random       (/ *seed* modulus)
  )
)

(defun vk_EntNumSubst (/ From To Diff SS Ent)
  (initget 0)
  (setq From (getint "From: "))
  (while (progn (initget 0) (not (> (setq To (getint "To: ")) From))))
  (setq Diff (- To From))
  (while (setq SS (ssget ":S" (list (cons 0 "TEXT"))))
    (setq Ent (entget (ssname SS 0)))
    (entmod
      (subst (cons 1
           (vl-princ-to-string
             (- To (atoi (rtos (* Diff (vk_RandNum)) 2 0)))
           )
         )
         (assoc 1 Ent)
         Ent
      )
    )
  )
  (princ)
)

(defun c:pointrand (/ ax ay ah h0 pt dx dy dh x y h)
  (setq h0 (getdist "\nHeight point: "))
  (setq ax (getdist "\nDeviation X: "))
  (setq ay (getdist "\nDeviation Y: "))
  (setq ah (getdist "\nDeviation H: "))
  (setq pt (list 0 0 0))
  (while pt
    (progn
      (setq pt (getpoint "\nSelect point: "))
      (if (not pt)
        (princ "\nNot selected.")
        (progn
          (setq
            dx (if (not ax) 0 (- ax (* (vk_RandNum) (+ ax ax))))
            dy (if (not ay) 0 (- ay (* (vk_RandNum) (+ ay ay))))
            dh (if (not ah) 0 (- ah (* (vk_RandNum) (+ ah ah))))
          )
          (setq
            x (+ (car pt) dx)
            y (+ (cadr pt) dy)
            h (if (not h0) (+ (caddr pt) dh) (+ h0 dh))
          )
          (command 
            "_POINT" 
            (list x y h)
          )
        )
      )
    )
  )
  (princ)
)
