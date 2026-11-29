(defun round-to-nearest (val base lav)
  ;; Round of (0.5 * lav)
  (+ base (* lav (fix (+ 0.5 (/ (- val base) lav)))))
)

(defun c:AdjustTextHeight (/ ss i ent lav heightText heightNew heightStep)
  (setq heightBase (getreal "\nBase height?\t"))
  (setq heightStep (getreal "\nStep height?\t"))
  (cond
    ((not heightStep) (setq lav 0.5))
    ((> heightStep 0.0) (setq lav heightStep))
    (T (setq lav 0.5))
  )
  (setq ss (ssget "X" '((0 . "TEXT,MTEXT")))) ; Get texts
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))               ; Get one text
        (setq heightText (cdr (assoc 40 (entget ent)))) ; Current height text

        ;; Round current height text
        (cond
          ((> heightText heightStep) (setq heightNew (round-to-nearest heightText heightBase lav)))
          (T (setq heightNew lav))
        )

        ;; Update text height
        (if (/= heightText heightNew)
          (progn
            (entmod (subst (cons 40 heightNew) (assoc 40 (entget ent)) (entget ent)))
            (entupd ent)
          )
        )

        (setq i (1+ i))
      )
      (princ (strcat "\nText height update for all objects (" (rtos i 2 0) ")."))
    )
    (princ "\nNot found text objects.")
  )
  (princ)
)
