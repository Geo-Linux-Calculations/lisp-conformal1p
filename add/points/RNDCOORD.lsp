
(vl-load-com)

;; ============================================================
;; RNDCOORD 4.1
;; AutoCAD 2024 / Civil 3D 2024
;; ============================================================

(setq *rc-version* "4.1")
(setq *rc-copy-layer* "Deviations")

;; ============================================================
;; NUMBERS AND PRECISION PRESERVATION
;; ============================================================

(defun rc-number (s /)
  (if (and s (= (type s) 'STR) (> (strlen s) 0))
    (distof (vl-string-translate "," "." s) 2)
    nil
  )
)

(defun rc-load-raw (name default / v)
  (setq v (getenv name))
  (if (and v (= (type v) 'STR) (> (strlen v) 0))
    v
    default
  )
)

(defun rc-load-precision ()

  (setq *rc-xmin-s* (rc-load-raw "RNDCOORD_XMIN_S" "-0.150"))
  (setq *rc-xmax-s* (rc-load-raw "RNDCOORD_XMAX_S" "0.150"))

  (setq *rc-ymin-s* (rc-load-raw "RNDCOORD_YMIN_S" "-0.150"))
  (setq *rc-ymax-s* (rc-load-raw "RNDCOORD_YMAX_S" "0.150"))

  (setq *rc-hmin-s* (rc-load-raw "RNDCOORD_HMIN_S" "-0.100"))
  (setq *rc-hmax-s* (rc-load-raw "RNDCOORD_HMAX_S" "0.100"))

  (princ)
)

(defun rc-save-precision ()

  (setenv "RNDCOORD_XMIN_S" *rc-xmin-s*)
  (setenv "RNDCOORD_XMAX_S" *rc-xmax-s*)

  (setenv "RNDCOORD_YMIN_S" *rc-ymin-s*)
  (setenv "RNDCOORD_YMAX_S" *rc-ymax-s*)

  (setenv "RNDCOORD_HMIN_S" *rc-hmin-s*)
  (setenv "RNDCOORD_HMAX_S" *rc-hmax-s*)

  (princ)
)

;; ============================================================
;; SETTINGS
;; ============================================================

(defun rc-get-toggle (name default / s)
  (setq s (getenv name))
  (cond
    ((= s "1") T)
    ((= s "0") nil)
    (T default)
  )
)

(defun rc-load-settings ()

  (rc-load-precision)

  (setq *rc-xmin* (rc-number *rc-xmin-s*))
  (setq *rc-xmax* (rc-number *rc-xmax-s*))

  (setq *rc-ymin* (rc-number *rc-ymin-s*))
  (setq *rc-ymax* (rc-number *rc-ymax-s*))

  (setq *rc-hmin* (rc-number *rc-hmin-s*))
  (setq *rc-hmax* (rc-number *rc-hmax-s*))

  (setq *rc-x* (rc-get-toggle "RNDCOORD_X" T))
  (setq *rc-y* (rc-get-toggle "RNDCOORD_Y" T))
  (setq *rc-h* (rc-get-toggle "RNDCOORD_H" T))

  (setq *rc-copy* (rc-get-toggle "RNDCOORD_COPY" nil))

  (princ)
)

(defun rc-save-settings ()

  (rc-save-precision)

  (setenv "RNDCOORD_X" (if *rc-x* "1" "0"))
  (setenv "RNDCOORD_Y" (if *rc-y* "1" "0"))
  (setenv "RNDCOORD_H" (if *rc-h* "1" "0"))

  (setenv "RNDCOORD_COPY" (if *rc-copy* "1" "0"))

  (princ)
)

(rc-load-settings)

;; ============================================================
;; RANDOM NUMBER GENERATOR
;; ============================================================

(setq *rc-seed* 1)

(defun rc-init-random (/ d ms)

  (setq d (getvar "DATE"))
  (setq ms (getvar "MILLISECS"))

  (setq *rc-seed*
    (rem
      (+ (fix (* (- d (fix d)) 86400000.0))
         ms
         (fix (* d 1000000.0)))
      2147483646
    )
  )

  (if (< *rc-seed* 1)
    (setq *rc-seed* 1)
  )
)

(defun rc-random ()

  (setq *rc-seed*
    (rem (* *rc-seed* 48271) 2147483647)
  )

  (/ (float *rc-seed*) 2147483647.0)
)

(defun rc-rnd (a b)
  (+ a (* (rc-random) (- b a)))
)

;; ============================================================
;; XYZ CHANGE
;; ============================================================

(defun rc-change (p)

  (list

    (+ (car p)
       (if *rc-x*
         (rc-rnd *rc-xmin* *rc-xmax*)
         0.0
       )
    )

    (+ (cadr p)
       (if *rc-y*
         (rc-rnd *rc-ymin* *rc-ymax*)
         0.0
       )
    )

    (+ (if (caddr p) (caddr p) 0.0)
       (if *rc-h*
         (rc-rnd *rc-hmin* *rc-hmax*)
         0.0
       )
    )
  )
)

;; ============================================================
;; THE USUAL POINT
;; ============================================================

(defun rc-point (e / d p)

  (setq d (entget e))
  (setq p (cdr (assoc 10 d)))

  (if p
    (progn

      (setq d
        (subst
          (cons 10 (rc-change p))
          (assoc 10 d)
          d
        )
      )

      (if (entmod d) 1 0)
    )

    0
  )
)

;; ============================================================
;; 2D LWPOLYLINE
;; ONLY THE X AND Y VERTICES CHANGE
;; ============================================================

(defun rc-lwpoly (e / d nd n item p np)

  (setq d (entget e))
  (setq n 0)

  (if (or *rc-x* *rc-y*)

    (progn

      (setq nd
        (mapcar

          '(lambda (item)

             (if (= (car item) 10)

               (progn

                 (setq p (cdr item))

                 (setq np
                   (list

                     (+ (car p)
                        (if *rc-x*
                          (rc-rnd *rc-xmin* *rc-xmax*)
                          0.0
                        )
                     )

                     (+ (cadr p)
                        (if *rc-y*
                          (rc-rnd *rc-ymin* *rc-ymax*)
                          0.0
                        )
                     )
                   )
                 )

                 (setq n (1+ n))

                 (cons 10 np)
               )

               item
             )
           )

          d
        )
      )

      (if (entmod nd) n 0)
    )

    0
  )
)

;; ============================================================
;; OLD 2D AND 3D POLYLINE
;; ============================================================

(defun rc-poly (e / d flags is3d v vd p np n)

  (setq d (entget e))
  (setq flags (cdr (assoc 70 d)))

  (if (null flags)
    (setq flags 0)
  )

  (if (/= 0 (logand flags 80))

    0

    (progn

      (setq is3d (= 8 (logand flags 8)))
      (setq n 0)
      (setq v (entnext e))

      (while
        (and v
          (/= "SEQEND"
              (cdr (assoc 0 (entget v)))
          )
        )

        (setq vd (entget v))

        (if (= "VERTEX" (cdr (assoc 0 vd)))

          (progn

            (setq p (cdr (assoc 10 vd)))

            (if p

              (progn

                (if is3d

                  (setq np (rc-change p))

                  (setq np
                    (list

                      (+ (car p)
                         (if *rc-x*
                           (rc-rnd *rc-xmin* *rc-xmax*)
                           0.0
                         )
                      )

                      (+ (cadr p)
                         (if *rc-y*
                           (rc-rnd *rc-ymin* *rc-ymax*)
                           0.0
                         )
                      )

                      (if (caddr p)
                        (caddr p)
                        0.0
                      )
                    )
                  )
                )

                (if (or is3d *rc-x* *rc-y*)

                  (progn

                    (setq vd
                      (subst
                        (cons 10 np)
                        (assoc 10 vd)
                        vd
                      )
                    )

                    (if (entmod vd)
                      (setq n (1+ n))
                    )
                  )
                )
              )
            )
          )
        )

        (setq v (entnext v))
      )

      (entupd e)

      n
    )
  )
)

;; ============================================================
;; CIVIL 3D COGO POINT
;; ============================================================

(defun rc-cogo (e / obj x y h changed)

  (setq obj (vlax-ename->vla-object e))
  (setq changed 0)

  (if *rc-x*

    (progn

      (setq x (vlax-get-property obj 'Easting))

      (vlax-put-property
        obj
        'Easting
        (+ x (rc-rnd *rc-xmin* *rc-xmax*))
      )

      (setq changed 1)
    )
  )

  (if *rc-y*

    (progn

      (setq y (vlax-get-property obj 'Northing))

      (vlax-put-property
        obj
        'Northing
        (+ y (rc-rnd *rc-ymin* *rc-ymax*))
      )

      (setq changed 1)
    )
  )

  (if *rc-h*

    (progn

      (setq h (vlax-get-property obj 'Elevation))

      (vlax-put-property
        obj
        'Elevation
        (+ h (rc-rnd *rc-hmin* *rc-hmax*))
      )

      (setq changed 1)
    )
  )

  changed
)

;; ============================================================
;; CREATING A DCL WINDOW
;; ============================================================

(defun rc-create-dialog (/ folder fn f)

  (setq folder (getvar "TEMPPREFIX"))

  (if (not (and folder (= (type folder) 'STR)))
    (setq folder (getenv "TEMP"))
  )

  (if (not (and folder (= (type folder) 'STR)))
    (setq folder (getvar "DWGPREFIX"))
  )

  (if (not (and folder (= (type folder) 'STR)))
    (setq folder "")
  )

  (if (> (strlen folder) 0)
    (if (not
          (member
            (substr folder (strlen folder) 1)
            (list "\\" "/")
          )
        )
      (setq folder (strcat folder "\\"))
    )
  )

  (setq fn (strcat folder "RNDCOORD_TEMP.dcl"))
  (setq f (open fn "w"))

  (if f
    (progn

      (write-line "rndcoord : dialog {" f)
      (write-line "label = \"Random change of coordinates\";" f)

      (write-line ": boxed_column {" f)
      (write-line "label = \"Change Parameters\";" f)

      (write-line ": row {" f)
      (write-line ": text { label = \"The coordinate\"; width = 12; }" f)
      (write-line ": text { label = \"Change\"; width = 10; }" f)
      (write-line ": text { label = \"From\"; width = 12; }" f)
      (write-line ": text { label = \"To\"; width = 12; }" f)
      (write-line "}" f)

      ;; X
      (write-line ": row {" f)
      (write-line ": text { label = \"X\"; width = 12; }" f)

      (write-line
        (strcat
          ": toggle { key = \"cx\"; label = \"\"; value = \""
          (if *rc-x* "1" "0")
          "\"; }"
        ) f
      )

      (write-line
        (strcat
          ": edit_box { key = \"xmin\"; edit_width = 10; value = \""
          *rc-xmin-s*
          "\"; }"
        ) f
      )

      (write-line
        (strcat
          ": edit_box { key = \"xmax\"; edit_width = 10; value = \""
          *rc-xmax-s*
          "\"; }"
        ) f
      )

      (write-line "}" f)

      ;; Y
      (write-line ": row {" f)
      (write-line ": text { label = \"Y\"; width = 12; }" f)

      (write-line
        (strcat
          ": toggle { key = \"cy\"; label = \"\"; value = \""
          (if *rc-y* "1" "0")
          "\"; }"
        ) f
      )

      (write-line
        (strcat
          ": edit_box { key = \"ymin\"; edit_width = 10; value = \""
          *rc-ymin-s*
          "\"; }"
        ) f
      )

      (write-line
        (strcat
          ": edit_box { key = \"ymax\"; edit_width = 10; value = \""
          *rc-ymax-s*
          "\"; }"
        ) f
      )

      (write-line "}" f)

      ;; H
      (write-line ": row {" f)
      (write-line ": text { label = \"Height H\"; width = 12; }" f)

      (write-line
        (strcat
          ": toggle { key = \"ch\"; label = \"\"; value = \""
          (if *rc-h* "1" "0")
          "\"; }"
        ) f
      )

      (write-line
        (strcat
          ": edit_box { key = \"hmin\"; edit_width = 10; value = \""
          *rc-hmin-s*
          "\"; }"
        ) f
      )

      (write-line
        (strcat
          ": edit_box { key = \"hmax\"; edit_width = 10; value = \""
          *rc-hmax-s*
          "\"; }"
        ) f
      )

      (write-line "}" f)
      (write-line "}" f)

      ;; Copy mode
      (write-line ": boxed_column {" f)
      (write-line "label = \"Processing method\";" f)

      (write-line
        (strcat
          ": toggle { key = \"copy\"; "
          "label = \"Create copies on a new layer\"; "
          "value = \""
          (if *rc-copy* "1" "0")
          "\"; }"
        ) f
      )

      (write-line "}" f)

      (write-line
        ": text { label = \"2D: only the X and Y vertices are changed.\"; }"
        f
      )

      (write-line
        ": text { label = \"3D: X, Y, and H. change.\"; }"
        f
      )

      (write-line
        ": text { label = \"The settings are saved between runs of AutoCAD.\"; }"
        f
      )

      (write-line "spacer;" f)

      (write-line ": row {" f)
      (write-line ": spacer { }" f)

      (write-line
        ": button { key = \"accept\"; label = \"Apply\"; is_default = true; width = 16; }"
        f
      )

      (write-line
        ": button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; width = 16; }"
        f
      )

      (write-line ": spacer { }" f)
      (write-line "}" f)
      (write-line "}" f)

      (close f)

      fn
    )

    nil
  )
)

;; ============================================================
;; END OF PART 1 OF 2
;; ============================================================

;; ============================================================
;; LAUNCHING THE WINDOW AND READING THE PARAMETERS
;; ============================================================

(defun rc-dialog (/ fn id result data)

  (setq *rc-dialog-data* nil)
  (setq fn (rc-create-dialog))

  (if (not (and fn (= (type fn) 'STR)))

    (progn
      (alert "The settings window could not be created.")
      nil
    )

    (progn

      (setq id
        (vl-catch-all-apply
          'load_dialog
          (list fn)
        )
      )

      (if (or
            (vl-catch-all-error-p id)
            (not (numberp id))
            (<= id 0)
          )

        (progn
          (if (findfile fn)
            (vl-file-delete fn)
          )
          (alert "The settings window could not load.")
          nil
        )

        (progn

          (if (new_dialog "rndcoord" id)

            (progn

              (action_tile
                "accept"
                (strcat
                  "(setq *rc-dialog-data* "
                  "(list "
                  "(get_tile \"cx\") "
                  "(get_tile \"cy\") "
                  "(get_tile \"ch\") "
                  "(get_tile \"xmin\") "
                  "(get_tile \"xmax\") "
                  "(get_tile \"ymin\") "
                  "(get_tile \"ymax\") "
                  "(get_tile \"hmin\") "
                  "(get_tile \"hmax\") "
                  "(get_tile \"copy\") "
                  ")) "
                  "(done_dialog 1)"
                )
              )

              (action_tile "cancel" "(done_dialog 0)")

              (setq result (start_dialog))

              (if (= result 1)

                (progn

                  (setq data *rc-dialog-data*)

                  (if (and data (= (length data) 10))

                    (progn

                      (setq *rc-x* (= (nth 0 data) "1"))
                      (setq *rc-y* (= (nth 1 data) "1"))
                      (setq *rc-h* (= (nth 2 data) "1"))

                      (setq *rc-copy* (= (nth 9 data) "1"))

                      ;; We keep the original accuracy
                      (setq *rc-xmin-s* (vl-string-translate "," "." (nth 3 data)))
                      (setq *rc-xmax-s* (vl-string-translate "," "." (nth 4 data)))

                      (setq *rc-ymin-s* (vl-string-translate "," "." (nth 5 data)))
                      (setq *rc-ymax-s* (vl-string-translate "," "." (nth 6 data)))

                      (setq *rc-hmin-s* (vl-string-translate "," "." (nth 7 data)))
                      (setq *rc-hmax-s* (vl-string-translate "," "." (nth 8 data)))

                      ;; Numbers for calculations
                      (setq *rc-xmin* (rc-number *rc-xmin-s*))
                      (setq *rc-xmax* (rc-number *rc-xmax-s*))

                      (setq *rc-ymin* (rc-number *rc-ymin-s*))
                      (setq *rc-ymax* (rc-number *rc-ymax-s*))

                      (setq *rc-hmin* (rc-number *rc-hmin-s*))
                      (setq *rc-hmax* (rc-number *rc-hmax-s*))

                      T
                    )

                    nil
                  )
                )

                nil
              )
            )

            nil
          )

          (unload_dialog id)

          (if (findfile fn)
            (vl-file-delete fn)
          )

          (and (= result 1) *rc-dialog-data*)
        )
      )
    )
  )
)

;; ============================================================
;; CHECKING RANGES
;; ============================================================

(defun rc-range-valid (enabled mn mx)

  (if enabled
    (and
      (numberp mn)
      (numberp mx)
      (<= mn mx)
    )
    T
  )
)

(defun rc-valid ()

  (and

    (or *rc-x* *rc-y* *rc-h*)

    (rc-range-valid *rc-x* *rc-xmin* *rc-xmax*)

    (rc-range-valid *rc-y* *rc-ymin* *rc-ymax*)

    (rc-range-valid *rc-h* *rc-hmin* *rc-hmax*)
  )
)

;; ============================================================
;; CREATING A LAYER FOR COPIES
;; ============================================================

(defun rc-ensure-copy-layer ()

  (if (not (tblsearch "LAYER" *rc-copy-layer*))

    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 *rc-copy-layer*)
        '(70 . 0)
        '(62 . 7)
        (cons 6 "Continuous")
      )
    )
  )

  (if (tblsearch "LAYER" *rc-copy-layer*)
    T
    nil
  )
)

;; ============================================================
;; CREATING A COPY OF AN OBJECT
;; ============================================================

(defun rc-copy-object (e / obj cp)

  (if (rc-ensure-copy-layer)

    (progn
      (setq obj (vlax-ename->vla-object e))
      (setq cp (vla-copy obj))
      (vla-put-layer cp *rc-copy-layer*)
      (vlax-vla-object->ename cp)
    )

    nil
  )
)

;; ============================================================
;; CREATING A NEW COGO POINT VIA CIVIL 3D COM
;; The starting point does not change
;; The number is assigned automatically by Civil 3D
;; ============================================================

(defun rc-cogo-copy
  (e / src civ pts p np new desc ename result)

  (setq src (vlax-ename->vla-object e))
  (setq civ (rc-civil-document))

  (if (null civ)
    (progn
      (prompt "\nCouldn't get Civil 3D.")
      nil
    )

    (progn

      ;; Getting a collection of COGO points

      (setq pts (vlax-get-property civ 'Points))

      ;; We read the coordinates of the starting point
      (setq p
        (list
          (vlax-get-property src 'Easting)
          (vlax-get-property src 'Northing)
          (vlax-get-property src 'Elevation)
        )
      )

      ;; Calculating new coordinates
      (setq np (rc-change p))

      ;; Getting a description of the starting point
      (setq desc
        (vl-catch-all-apply
          'vlax-get-property
          (list src 'RawDescription)
        )
      )

      (if (vl-catch-all-error-p desc)
        (setq desc "")
      )

      ;; Creating a completely new COGO point
      ;; Civil 3D independently assigns a unique number
      (setq new
        (vl-catch-all-apply
          'vlax-invoke-method
          (list pts 'Add (vlax-3d-point np))
        )
      )

      (if (vl-catch-all-error-p new)

        (progn
          (prompt
            (strcat
              "\nError creating a COGO copy: "
              (vl-catch-all-error-message new)
            )
          )
          nil
        )

        (progn

          ;; Transferring the description
          (vl-catch-all-apply
            'vlax-put-property
            (list new 'RawDescription desc)
          )

          ;; Moving a new point to a separate layer
          (setq result
            (vl-catch-all-apply
              'vlax-put-property
              (list new 'Layer *rc-copy-layer*)
            )
          )

          ;; Getting the name of the created object
          (setq ename
            (vl-catch-all-apply
              'vlax-vla-object->ename
              (list new)
            )
          )

          (if (or
                (vl-catch-all-error-p ename)
                (null ename)
              )

            nil

            ename
          )
        )
      )
    )
  )
)


;; ============================================================
;; GETTING A CIVIL 3D DOCUMENT
;; ============================================================

(defun rc-civil-document (/ acad result)

  (setq acad (vlax-get-acad-object))

  (setq result
    (vl-catch-all-apply
      'vla-GetInterfaceObject
      (list acad "AeccXUiLand.AeccApplication.13.6")
    )
  )

  (if (vl-catch-all-error-p result)
    nil
    (vlax-get-property result 'ActiveDocument)
  )
)

;; ============================================================
;; END OF PART 2A
;; ============================================================

;; ============================================================
;; ADDING COGO POINTS TO A GROUP
;; ============================================================

(defun rc-cogo-add-group-list
  (entities / civ groups grp qb old numbers e obj num
              new failed)

  (setq numbers nil)
  (setq failed 0)

  ;; Collecting the numbers of all new points
  (foreach e entities

    (setq num nil)

    (setq obj
      (vl-catch-all-apply
        'vlax-ename->vla-object
        (list e)
      )
    )

    (if (not (vl-catch-all-error-p obj))

      (progn

        (setq num
          (vl-catch-all-apply
            'vlax-get-property
            (list obj 'Number)
          )
        )

        (if (vl-catch-all-error-p num)

          (setq num
            (vl-catch-all-apply
              'vlax-get-property
              (list obj 'PointNumber)
            )
          )
        )

        (if (and
              (not (vl-catch-all-error-p num))
              (numberp num)
            )

          (setq numbers
            (cons (itoa (fix num)) numbers)
          )

          (setq failed (1+ failed))
        )
      )

      (setq failed (1+ failed))
    )
  )

  ;; Getting Civil 3D
  (if numbers

    (progn

      (setq civ (rc-civil-document))

      (if civ

        (progn

          (setq groups
            (vlax-get-property civ 'PointGroups)
          )

          ;; Looking for a Rejection group
          (setq grp
            (vl-catch-all-apply
              'vlax-invoke-method
              (list groups 'Item "Deviations")
            )
          )

          ;; Creating a group if it is missing
          (if (vl-catch-all-error-p grp)

            (setq grp
              (vl-catch-all-apply
                'vlax-invoke-method
                (list groups 'Add "Deviations")
              )
            )
          )

          (if (vl-catch-all-error-p grp)

            (progn
              (prompt "\nFailed to create a Rejection group.")
              nil
            )

            (progn

              (setq qb
                (vlax-get-property grp 'QueryBuilder)
              )

              (setq old
                (vlax-get-property qb 'IncludeNumbers)
              )

              ;; Creating a list of numbers
              (setq numbers (reverse numbers))

              (setq new (car numbers))

              (foreach num (cdr numbers)
                (setq new (strcat new "," num))
              )

              ;; We keep the previous numbers
              (if (and
                    old
                    (= (type old) 'STR)
                    (> (strlen old) 0)
                  )

                (setq new (strcat old "," new))
              )

              ;; Writing down the numbers
              (vlax-put-property
                qb
                'IncludeNumbers
                new
              )

              ;; We update the group once
              (vlax-invoke-method grp 'Update)

              (prompt
                (strcat
                  "\nPoints added to the Deviation group: "
                  (itoa (length numbers))
                )
              )

              (if (> failed 0)
                (prompt
                  (strcat
                    "\nCouldn't identify the point numbers: "
                    (itoa failed)
                  )
                )
              )

              T
            )
          )
        )

        (progn
          (prompt "\nThe Civil 3D document could not be retrieved.
")
          nil
        )
      )
    )

    nil
  )
)

;; ============================================================
;; OBJECT PROCESSING
;; ============================================================

(defun rc-process (e / typ)

  (setq typ (cdr (assoc 0 (entget e))))

  (cond

    ((= typ "POINT")
      (rc-point e)
    )

    ((= typ "LWPOLYLINE")
      (rc-lwpoly e)
    )

    ((= typ "POLYLINE")
      (rc-poly e)
    )

    ((= typ "AECC_COGO_POINT")
      (rc-cogo e)
    )

    (T 0)
  )
)

;; ============================================================
;; THE MAIN COMMAND
;; ============================================================

(defun c:RNDCOORD
  (/ ss i e target typ total res errors olderr undo-open
     cogo-list group-result)

  (setq total 0)
  (setq errors 0)
  (setq undo-open nil)
  (setq cogo-list nil)

  (setq olderr *error*)

  ;; Error Handler
  (defun *error* (msg)

    (if undo-open

      (progn

        (vl-catch-all-apply
          '(lambda ()
             (command-s "_.UNDO" "_END")
           )
          nil
        )

        (setq undo-open nil)
      )
    )

    (setq *error* olderr)

    (if (and msg
             (/= msg "Function cancelled")
             (/= msg "quit / exit abort"))

      (prompt
        (strcat "\nError: " msg)
      )
    )

    (princ)
  )

  (if (rc-dialog)

    (if (rc-valid)

      (progn

        ;; Saving the settings
        (rc-save-settings)

        (prompt
          "\nSelect points and polylines: "
        )

        (setq ss
          (ssget
            '(
              (0 . "POINT,LWPOLYLINE,POLYLINE,AECC_COGO_POINT")
             )
          )
        )

        (if ss

          (progn

            ;; Creating a layer in advance
            (if *rc-copy*
              (rc-ensure-copy-layer)
            )

            ;; Initializing random numbers
            (rc-init-random)

            ;; One cancellation operation
            (command "_.UNDO" "_BEGIN")
            (setq undo-open T)

            (setq i 0)

            ;; Processing all objects
            (while (< i (sslength ss))

              (setq e (ssname ss i))

              (setq typ
                (cdr (assoc 0 (entget e)))
              )

              
;; ============================================================
;; MAKING A COPY AND PROCESSING
;; ============================================================

              (if *rc-copy*

                (if (= typ "AECC_COGO_POINT")

                  ;; COGO: creating a new point through Civil 3D
                  (setq target
                    (vl-catch-all-apply
                      'rc-cogo-copy
                      (list e)
                    )
                  )

                  ;; Other objects: normal copying
                  (setq target
                    (vl-catch-all-apply
                      'rc-copy-object
                      (list e)
                    )
                  )
                )

                ;; We work with the original object without copying it.
                (setq target e)
              )

              (if (or
                  (null target)
                  (vl-catch-all-error-p target)
                )

                (progn

                  (setq errors (1+ errors))

                  (prompt
                    "\nFailed to create a copy of the object."
                  )
                )

                (progn

                  ;; The COGO copy has already been created with random coordinates.
                  ;; You cannot change it again.

                  (if (and
                      *rc-copy*
                      (= typ "AECC_COGO_POINT")
                    )

                    (setq res 1)

                    ;; All other objects are treated as before.
                    (setq res
                      (vl-catch-all-apply
                        'rc-process
                        (list target)
                      )
                    )
                  )

                  (if (vl-catch-all-error-p res)

                    (progn

                      (setq errors (1+ errors))

                      (prompt
                        (strcat
                          "\nObject processing error: "
                          (vl-catch-all-error-message res)
                        )
                      )
                    )

                    (progn

                      (setq total (+ total res))

                      ;; Memorizing new COGO points
                      (if (and
                          *rc-copy*
                          (= typ "AECC_COGO_POINT")
                        )

                        (setq cogo-list
                          (cons target cogo-list)
                        )
                      )
                    )
                  )
                )
              )

              (setq i (1+ i))
            )

            ;; Adding all COGO copies to the group
            (if (and *rc-copy* cogo-list)

              (progn

                (setq group-result
                  (vl-catch-all-apply
                    'rc-cogo-add-group-list
                    (list (reverse cogo-list))
                  )
                )

                (if (or
                      (vl-catch-all-error-p group-result)
                      (not group-result)
                    )

                  (progn

                    (setq errors (1+ errors))

                    (prompt
                      "\nThe Rejection group could not be fully updated."
                    )
                  )
                )
              )
            )

            ;; Completion of the general operation
            (command "_.UNDO" "_END")
            (setq undo-open nil)

            (command "_.REGEN")

            ;; Final message
            (prompt
              (strcat

                "\n================================"

                "\nProcessing is completed."

                "\nChanged points and vertices: "
                (itoa total)

                "\nObject errors: "
                (itoa errors)

                "\nCreated COGO copies: "
                (itoa (length cogo-list))

                "\nTo cancel, use UNDO."

                "\n================================"
              )
            )
          )

          (prompt "\nThe objects are not selected.")
        )
      )

      (alert
        (strcat
          "Check the parameters!\n\n"
          "Select at least one coordinate.\n"
          "The minimum must not exceed the maximum.\n"
          "Check that the entered numbers are correct."
        )
      )
    )

    (prompt "\nThe command has been cancelled.")
  )

  (setq *error* olderr)

  (princ)
)

;; ============================================================
;; DOWNLOAD MESSAGE
;; ============================================================

(princ "\n================================")
(princ "\nRNDCOORD 4.1 загружена.")
(princ "\nLaunch Command: RNDCOORD")
(princ "\nAutoCAD 2024 / Civil 3D 2024")
(princ "\n================================")

(princ)

;; ============================================================
;; END OF FILE RNDCOORD.LSP
;; ============================================================
