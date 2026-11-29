;; (DET3 1 2 3 4 5 6 7 8 9)
;; ==> 0
;; (det '((1 0 3 7 5 1 1 2 0)
;; ==> 25
(defun DET3 (A11 A12 A13 A21 A22 A23 A31 A32 A33)
  (+
    (* A11 (- (* A22 A33) (* A23 A32)))
    (* A12 (- (* A23 A31) (* A21 A33)))
    (* A13 (- (* A21 A32) (* A22 A31)))
  )
)
;; (L-L0)^2/(2*a)
(defun CATENATAYLOR2 (L L0 A / DL)
  (setq
    DL (- L L0)
  )
  (/ (* DL DL) (* A 2.0))
)
;; (L-L0)^4/(24*a^3)
(defun CATENATAYLOR4 (L L0 A / DL)
  (setq
    DL (- L L0)
  )
  (/ (* DL DL DL DL) (* A A A 24.0))
)
;; (L-L0)^6/(720*a^5)
(defun CATENATAYLOR6 (L L0 A / DL)
  (setq
    DL (- L L0)
  )
  (/ (* DL DL DL DL DL DL) (* A A A A A 720.0))
)
;; catena = a*cosh((L-L0)/a)+Z0
;; k. Z = Taylor(catena,L,L0,2k):
;; 1. Z = Z0+a+(L-L0)^2/(2*a)
;; 2. Z = Z0+a+(L-L0)^2/(2*a)+(L-L0)^4/(24*a^3)
;; 3. Z = Z0+a+(L-L0)^2/(2*a)+(L-L0)^4/(24*a^3)+(L-L0)^6/(720*a^5)
;; PS:
;; i. Z = Z0+a+sum[(L-L0)^(2k)/((2k)!*a^(2k-1)),k=1..i]
(defun C:CATENAT6SL
  (/ SS PTS_ALL N PTS_SUM PTS_MID PT DX DY R2 LMAX P1 P2
    LEN LENT LENC GX GY X_PROJ Z_VAL PTS_DATA
    L Z L2 L3 L4 SL1 SL2 SL3 SL4 SZ SLZ SL2Z
    DA DC2 DC1 DC0 C2 C1 C0 A L0 ZMIN Z0 ZT DZ2 DZ4 DZ6
    Z_MEAN Z_PRED SS_RES SS_TOT
    Z1 Z2 L_SAG L_TEST MAX_SAG CUR_SAG STEP
    L_GEN PX PY PZ PT3D GEN_PTS MAX_RES WARN_IDX IDX RESID
    PZ_P2 PT_P2
    ;; Variables for calculating the sag boom
    Z1 Z2 MAX_SAG X_SAG X_TEST Z_PAR Z_CHORD CUR_SAG
  )

  (vl-load-com)

  ;; 1. Selection of suspension points
  (prompt "\nSelect POINT to catena: ")
  (setq SS (ssget '((0 . "POINT"))))

  ;; 2. Search line (P1-P2)
  (princ "\n\n=== LINE ===")
  (cond
    ((not SS) (progn (princ "\nNo points selected.") (exit)))
    ((< (sslength SS) 2) (progn (princ "\nSelect at least 2 points.") (exit)))
    (T
      (setq PTS_ALL
        (vl-remove-if-not
          '(lambda (X) (eq (car X) 10))
          (apply 'append 
            (mapcar 'entget 
              (vl-remove-if 'listp 
                (mapcar 'cadr (ssnamex SS))
              )
            )
          )
        )
      )
      
      (setq
        PTS_ALL (mapcar 'cdr PTS_ALL)
        N (length PTS_ALL)
        PTS_SUM (apply 'mapcar (cons '+ PTS_ALL))
        PTS_MID (mapcar '/ PTS_SUM (list N N N))
      )

      (setq
        LMAX 0.0
      )
      (foreach PT PTS_ALL
        (setq
          DX (- (car PT) (car PTS_MID))
          DY (- (cadr PT) (cadr PTS_MID))
          R2 (+ (* DX DX) (* DY DY))
        )
        (if (> R2 LMAX)
          (setq
            P1 PT
            LMAX R2
          )
        )
      )

      (princ (strcat "\nP1: " (rtos (car P1) 2 3) "  " (rtos (cadr P1) 2 3) "  " (rtos (caddr P1) 2 3)))

      (setq
        LMAX 0.0
      )
      (foreach PT PTS_ALL
        (setq
          DX (- (car PT) (car P1))
          DY (- (cadr PT) (cadr P1))
          R2 (+ (* DX DX) (* DY DY))
        )
        (if (> R2 LMAX)
          (setq
            P2 PT
            LMAX R2
          )
        )
      )

      (princ (strcat "\nP2: " (rtos (car P2) 2 3) "  " (rtos (cadr P2) 2 3) "  " (rtos (caddr P2) 2 3)))
    )
  )

  ;; 3. Vector and baseline length
  (setq
    DX (- (car P2) (car P1))
    DY (- (cadr P2) (cadr P1))
    LEN (sqrt (+ (* DX DX) (* DY DY)))
    LENT (* LEN 1e-12)
    LENC (/ 1.0 (* LEN 2.0))
  )
  (princ (strcat "\nLEN: " (rtos LEN 2 3)))

  (if (equal LEN 0 1e-6)
    (progn
      (princ "\nERROR: The points P1 and P2 coincide in the plan!")
      (exit)
    )
  )

  (setq
    GX (/ DX LEN)
    GY (/ DY LEN)
  )
  (princ (strcat "\nGX: " (rtos GX 2 6) " GY: " (rtos GY 2 6)))

  ;; 4. Target projection and data collection
  (setq PTS_DATA '())
  (foreach PT PTS_ALL
    (setq
      DX (- (car PT) (car P1))
      DY (- (cadr PT) (cadr P1))
      X_PROJ (+ (* DX GX) (* DY GY))
      Z_VAL (caddr PT)
    )
    (setq PTS_DATA (cons (list X_PROJ Z_VAL) PTS_DATA))
  )
  (setq PTS_DATA (vl-sort PTS_DATA '(lambda (A B) (< (car A) (car B)))))
  (setq N (float (length PTS_DATA)))

  ;; 5. Control table
  (princ "\n\n=== WIRE PROFILE DATA ===")
  (princ "\nPicketage (m)  |    Mark (m)")
  (princ "\n---------------|----------------")
  (foreach PT PTS_DATA
    (princ (strcat "\n  " (rtos (car PT) 2 3) "      |      " (rtos (cadr PT) 2 3)))
  )

  (princ "\n\ncatena = a*cosh((L-L0)/a)+Z0")
  ;; 6. Accumulation of sums for OLS
  (princ "\n\n=== APPROXIMATION FORMULA ===")
  (setq
     SL1 0.0
     SL2 0.0
     SL3 0.0
     SL4 0.0
     SZ 0.0
     SLZ 0.0
     SL2Z 0.0
  )
  (foreach PT PTS_DATA
    (setq
      L (car PT)
      Z (cadr PT)
      L2 (* L L)
      L3 (* L L2)
      L4 (* L L3)
    )
    (setq
      SL1 (+ SL1 L)
      SL2 (+ SL2 L2)
      SL3 (+ SL3 L3)
      SL4 (+ SL4 L4)
    )
    (setq
      SZ (+ SZ Z)
      SLZ (+ SLZ (* L Z))
      SL2Z (+ SL2Z (* L2 Z))
    )
  )

  ;; 7. Solving the system using the Kramer method
  (setq
    DA (DET3 SL4 SL3 SL2 SL3 SL2 SL1 SL2 SL1 N)
  )

  (if (equal DA 0 1e-12) (progn (princ "\nERROR: A degenerate matrix!") (exit)))

  (princ "\nPower 2")
  (princ "\nZ = Z0+a+(L-L0)^2/(2*a)")
  (setq
    DC2 (DET3 SL2Z SL3 SL2 SLZ SL2 SL1 SZ SL1 N)
    DC1 (DET3 SL4 SL2Z SL2 SL3 SLZ SL1 SL2 SZ N)
    DC0 (DET3 SL4 SL3 SL2Z SL3 SL2 SLZ SL2 SL1 SZ)
  )
  (setq
    C2 (/ DC2 DA)
    C1 (/ DC1 DA)
    C0 (/ DC0 DA)
  )
  (if (> C2 LENC) (progn (princ (strcat "\nERROR: Bad coefficient C2!: " (rtos C2 2 15))) (exit)))
  (setq
    A (/ 1.0 (* C2 2.0))
    L0 (- 0.0 (/ C1 (* C2 2.0)))
    ZMIN (- C0 (/ (* C1 C1) (* C2 4.0)))
    Z0 (- ZMIN A)
  )
  (princ (strcat "\na = " (rtos A 2 4) "  L0 = " (rtos L0 2 4) "  Z0 = " (rtos Z0 2 4) "  Zmin = " (rtos ZMIN 2 4)))
  (if (< A LENT) (progn (princ "\nERROR: Bad coefficient A!") (exit)))

  (setq
     SZ 0.0
     SLZ 0.0
     SL2Z 0.0
  )
  (foreach PT PTS_DATA
    (setq
      L (car PT)
      Z (cadr PT)
      L2 (* L L)
      DZ4 (CATENATAYLOR4 L L0 A)
      ZT (- Z DZ4)
    )
    (setq
      SZ (+ SZ ZT)
      SLZ (+ SLZ (* L ZT))
      SL2Z (+ SL2Z (* L2 ZT))
    )
  )

  (princ "\nPower 4")
  (princ "\nZ = Z0+a+(L-L0)^2/(2*a)+(L-L0)^4/(24*a^3)")
  (setq
    DC2 (DET3 SL2Z SL3 SL2 SLZ SL2 SL1 SZ SL1 N)
    DC1 (DET3 SL4 SL2Z SL2 SL3 SLZ SL1 SL2 SZ N)
    DC0 (DET3 SL4 SL3 SL2Z SL3 SL2 SLZ SL2 SL1 SZ)
  )
  (setq
    C2 (/ DC2 DA)
    C1 (/ DC1 DA)
    C0 (/ DC0 DA)
  )
  (if (> C2 LENC) (progn (princ (strcat "\nERROR: Bad coefficient C2!: " (rtos C2 2 15))) (exit)))
  (setq
    A (/ 1.0 (* C2 2.0))
    L0 (- 0.0 (/ C1 (* C2 2.0)))
    ZMIN (- C0 (/ (* C1 C1) (* C2 4.0)))
    Z0 (- ZMIN A)
  )
  (princ (strcat "\na = " (rtos A 2 4) "  L0 = " (rtos L0 2 4) "  Z0 = " (rtos Z0 2 4) "  Zmin = " (rtos ZMIN 2 4)))
  (if (< A LENT) (progn (princ "\nERROR: Bad coefficient A!") (exit)))

  (setq
     SZ 0.0
     SLZ 0.0
     SL2Z 0.0
  )
  (foreach PT PTS_DATA
    (setq
      L (car PT)
      Z (cadr PT)
      L2 (* L L)
      DZ4 (CATENATAYLOR4 L L0 A)
      DZ6 (CATENATAYLOR6 L L0 A)
      ZT (- Z (+ DZ4 DZ6))
    )
    (setq
      SZ (+ SZ ZT)
      SLZ (+ SLZ (* L ZT))
      SL2Z (+ SL2Z (* L2 ZT))
    )
  )

  (princ "\nPower 6")
  (princ "\nZ = Z0+a+(L-L0)^2/(2*a)+(L-L0)^4/(24*a^3)+(L-L0)^6/(720*a^5)")
  (setq
    DC2 (DET3 SL2Z SL3 SL2 SLZ SL2 SL1 SZ SL1 N)
    DC1 (DET3 SL4 SL2Z SL2 SL3 SLZ SL1 SL2 SZ N)
    DC0 (DET3 SL4 SL3 SL2Z SL3 SL2 SLZ SL2 SL1 SZ)
  )
  (setq
    C2 (/ DC2 DA)
    C1 (/ DC1 DA)
    C0 (/ DC0 DA)
  )
  (if (> C2 LENC) (progn (princ (strcat "\nERROR: Bad coefficient C2!: " (rtos C2 2 15))) (exit)))
  (setq
    A (/ 1.0 (* C2 2.0))
    L0 (- 0.0 (/ C1 (* C2 2.0)))
    ZMIN (- C0 (/ (* C1 C1) (* C2 4.0)))
    Z0 (- ZMIN A)
  )
  (princ (strcat "\na = " (rtos A 2 4) "  L0 = " (rtos L0 2 4) "  Z0 = " (rtos Z0 2 4) "  Zmin = " (rtos ZMIN 2 4)))
  (if (< A LENT) (progn (princ "\nERROR: Bad coefficient A!") (exit)))

  ;; 8. Calculation of the confidence coefficient R2
  (setq
    Z_MEAN (/ SZ N)
    SS_RES 0.0
    SS_TOT 0.0
  )
  (foreach PT PTS_DATA
    (setq
      L (car PT)
      Z (cadr PT)
      DZ2 (CATENATAYLOR2 L L0 A)
      DZ4 (CATENATAYLOR4 L L0 A)
      DZ6 (CATENATAYLOR6 L L0 A)
      Z_PRED (+ Z0 A DZ2 DZ4 DZ6)
    )
    (setq
      SS_RES (+ SS_RES (expt (- Z Z_PRED) 2))
      SS_TOT (+ SS_TOT (expt (- Z Z_MEAN) 2))
    )
  )
  (setq
    R2 (if (equal SS_TOT 0 1e-12) 1.0 (- 1.0 (/ SS_RES SS_TOT)))
  )

  ;; 9. The output of the formula and the coefficient R2
  (princ "\n\nConfidence coefficient R2:")
  (princ (strcat "\nR2 = " (rtos R2 2 6)))
  (if (< R2 0.95) (princ "\nWARNING: Low R coefficient?. Check the shooting points."))

  ;; 10. Checking for residual deviations
  (princ "\n\n=== CHECKING FOR RESIDUAL DEVIATIONS ===")
  (setq
    MAX_RES 0.0
    WARN_IDX 0
    IDX 1
  )
  (foreach PT PTS_DATA
    (setq
      L (car PT)
      Z (cadr PT)
      DZ2 (CATENATAYLOR2 L L0 A)
      DZ4 (CATENATAYLOR4 L L0 A)
      DZ6 (CATENATAYLOR6 L L0 A)
      Z_PRED (+ Z0 A DZ2 DZ4 DZ6)
      RESID (- Z Z_PRED)
    )
    (if (> (abs RESID) MAX_RES) (setq MAX_RES (abs RESID) WARN_IDX IDX))
    (princ (strcat "\n  Point No." (itoa IDX) " | L=" (rtos L 2 2) " | Dev.: " (rtos RESID 2 3) " m " (if (> (abs RESID) 0.05) "!!" "OK")))
    (setq IDX (1+ IDX))
  )
  (princ (strcat "\nMaximum deviation: " (rtos MAX_RES 2 3) " m at point No." (itoa WARN_IDX)))

  ;; 11. Entering the generation step (moved above for use in arrow calculation)
  (setq STEP (getreal "\nEnter the point generation step or [ENTER]: "))
  (if (not STEP)
    (princ "\nNo generated points\n")
    (progn

      ;; 12. AUTOMATIC CALCULATION OF THE SAG BOOM (discrete method)
      (setq
        Z1 (caddr P1)
        Z2 (caddr P2)
        MAX_SAG 0.0
        L_SAG 0.0
        L_TEST 0.0
      )

      (while (<= L_TEST (+ LEN 1e-8))
        (setq
          DZ2 (CATENATAYLOR2 L_TEST L0 A)
          DZ4 (CATENATAYLOR4 L_TEST L0 A)
          DZ6 (CATENATAYLOR6 L_TEST L0 A)
          Z_PAR (+ Z0 A DZ2 DZ4 DZ6)
          Z_CHORD (+ Z1 (* (/ (- Z2 Z1) LEN) L_TEST))
          CUR_SAG (- Z_CHORD Z_PAR)
        )
        (if (> CUR_SAG MAX_SAG)
          (setq
            MAX_SAG CUR_SAG
            L_SAG L_TEST
          )
        )
        (setq L_TEST (+ L_TEST STEP))
      )
      (if (< MAX_SAG 0) (setq MAX_SAG 0.0))

      (princ "\n\n=== CALCULATION OF THE SAG BOOM ===")
      (princ (strcat "\nMaximum sag boom : " (rtos MAX_SAG 2 3) " m"))
      (princ (strcat "\nThe distance from P1 to the point : " (rtos L_SAG 2 3) " m"))

      ;; 13. Creating the PROVES layer
      (if (not (tblsearch "LAYER" "PROVES"))
        (entmake
          (list
            '(0 . "LAYER")
            '(100 . "AcDbSymbolTableRecord")
            '(100 . "AcDbLayerTableRecord")
            '(2 . "PROVES")
            '(70 . 0)
            '(62 . 30)
            '(6 . "Continuous")
            '(370 . 30)
          )
        )
      )

      ;; 14. Generating points
      (setq
        L_GEN 0.0
        GEN_PTS '()
      )
      (while (< L_GEN (- LEN 1e-6))
        (setq
          PX (+ (car P1) (* GX L_GEN))
          PY (+ (cadr P1) (* GY L_GEN))
          DZ2 (CATENATAYLOR2 L_GEN L0 A)
          DZ4 (CATENATAYLOR4 L_GEN L0 A)
          DZ6 (CATENATAYLOR6 L_GEN L0 A)
          PZ (+ Z0 A DZ2 DZ4 DZ6)
          PT3D (list PX PY PZ)
        )
        (setq GEN_PTS (cons PT3D GEN_PTS))
        (entmake
          (list
            '(0 . "POINT")
            (cons 10 PT3D)
            (cons 8 "PROVES")
            '(62 . 30)
          )
        )
        (setq L_GEN (+ L_GEN STEP))
      )
      (setq
        DZ2 (CATENATAYLOR2 LEN L0 A)
        DZ4 (CATENATAYLOR4 LEN L0 A)
        DZ6 (CATENATAYLOR6 LEN L0 A)
        PZ_P2 (+ Z0 A DZ2 DZ4 DZ6)
      )
      (setq PT_P2 (list (car P2) (cadr P2) PZ_P2))
      (setq GEN_PTS (cons PT_P2 GEN_PTS))
      (entmake
        (list
          '(0 . "POINT")
          (cons 10 PT_P2)
          (cons 8 "PROVES")
          '(62 . 30)
        )
      )
      (setq GEN_PTS (reverse GEN_PTS))

      ;; 15. Building a 3D polyline
      (if (>= (length GEN_PTS) 2)
        (progn
          (entmake
            (list
              '(0 . "POLYLINE")
              '(66 . 1)
              '(70 . 8)
              (cons 8 "PROVES")
              '(62 . 30)
              '(100 . "AcDbEntity")
              '(100 . "AcDb3dPolyline")
            )
          )
          (foreach PT3D GEN_PTS
            (entmake
              (list
                '(0 . "VERTEX")
                '(70 . 32)
                (cons 10 PT3D)
                (cons 8 "PROVES")
                '(62 . 30)
                '(100 . "AcDbEntity")
                '(100 . "AcDbVertex")
                '(100 . "AcDb3dVertex")
              )
            )
          )
          (entmake
            (list
              '(0 . "SEQEND")
              (cons 8 "PROVES")
              '(62 . 30)
              '(100 . "AcDbEntity")
              '(100 . "AcDbSeqEnd")
            )
          )
        )
      )
      (princ (strcat "\nCreated " (itoa (length GEN_PTS)) " points and a 3D polyline on the PROVES layer."))
    )
  )
  (princ)
)

(princ "\nCATENAT6SL uploaded. Enter the CATENAT6SL command to run.\n")
(princ)
