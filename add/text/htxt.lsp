;|
question from yalapenko:
Good afternoon, and maybe someone can help with lisp to calculate the difference.
The bottom line is that there are two single-line / multi-line texts with a height digit
and I would like to get their difference in a couple of clicks into a new text string.
I saw several calculators, but the constant choice of what the first one has
values it is necessary to subtract the second is extremely inconvenient.
For example, I wanted to select the text "172.23", then select "173.24"
and get a new text "-1.01" (if the answer is positive, then with a + sign, "+1.01").

http://geodesist.ru/members/1958.30261/
December 26, 2022
|;
(defun c:htxt (/)
  (setvar "PDMODE" 34)
  (setvar "PDSIZE" 1)
  (setq ss_red   (ssget "_X" (list (cons 0 "TEXT") (cons 8 "KART_red"))))
  (setq ss_black (ssget "_X" (list (cons 0 "TEXT") (cons 8 "KART_black"))))
  (setq f        (sslength ss_red))
  (setq p        (sslength ss_black))
  (repeat f
    (setq pt_red (cdr (assoc 10 (entget (setq txt_red (ssname ss_red (setq f (1- f))))))))
    (setq h_red (atof (cdr (assoc 1 (entget txt_red)))))
    (setq pt_black (cdr (assoc 10 (entget (setq txt_black (ssname ss_black (setq p (1- p))))))))
    (setq h_black  (atof (cdr (assoc 1 (entget txt_black)))))
    (while (>= p 0)
      (if (equal pt_red pt_black 3.0)
        (progn
          (setq dh (- h_red h_black) p -1)
          (if (> dh 0)
            (setq dh (strcat " +" (rtos dh 2 2)))
            (setq dh (strcat " " (rtos dh 2 2)))
          )
          (entmakex
            (list
              (cons 0 "TEXT")
              (cons 1 dh)
              (cons 62 1)
              (cons 100 "AcDbEntity")
              (cons 100 "AcDbText")
              (cons 8 "Difference")
              (cons 40 1.5)
              (cons 10 (mapcar '+ pt_red (list 4 -1.12 0)))
              (cons 50 0.0)
            )
          )
        )
        (progn
          (setq pt_black (cdr (assoc 10 (entget (setq txt_black (ssname ss_black (setq p (1- p))))))))
          (setq h_black  (atof (cdr (assoc 1 (entget txt_black)))))
        )
      )
    )
    (setq p (sslength ss_black))
  )
)
 ;|«Visual LISP© Format Options»
(100 1 2 2 nil " " 80 60 0 0 0 nil nil nil T)
;*** DO NOT add text under comments! ***|;
