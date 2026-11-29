;;; ============================================================================
;;; TEXTFACEVIEW: разворот TEXT/MTEXT/ATTRIB лицом к камере.
;;; примечание: один undo-блок, один REGEN, пропуск уже правильных.
;;; запуск: TEXTFACEVIEW
;;; ============================================================================

(setq *fv-angle-deg*   0.0)   ; угол доводки в градусах
(setq *fv-mode*        "set") ; "set" — установить; "add" — прибавить
(setq *fv-flip-normal* nil)   ; T — если текст окажется зеркальным

(defun c:TEXTFACEVIEW ( / ang norm ss i ent obj ip cnt curRot newRot doc
                      curNorm needUpdate eps)
  (vl-load-com)
  (setq ang (* *fv-angle-deg* (/ pi 180.0)))
  (setq norm (trans '(0.0 0.0 1.0) 2 0 T))
  (if *fv-flip-normal*
    (setq norm (mapcar '- '(0 0 0) norm))
  )
  (setq eps 1e-6)
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT,ATTRIB"))))
  (if ss
    (progn
      (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (vla-StartUndoMark doc)
      (setq i 0)
      (setq cnt 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))
        (setq curNorm (vlax-safearray->list
                        (vlax-variant-value (vla-get-Normal obj))))
        (setq needUpdate
          (or (> (abs (- (car   curNorm) (car   norm))) eps)
              (> (abs (- (cadr  curNorm) (cadr  norm))) eps)
              (> (abs (- (caddr curNorm) (caddr norm))) eps)))
        (if needUpdate
          (progn
            (setq ip (vlax-safearray->list
                       (vlax-variant-value (vla-get-InsertionPoint obj))))
            (setq curRot (if (vlax-property-available-p obj 'Rotation)
                           (vla-get-Rotation obj) 0.0))
            (setq newRot (if (= *fv-mode* "add") (+ curRot ang) ang))
            (vla-put-Normal obj (vlax-3d-point norm))
            (vla-put-InsertionPoint obj (vlax-3d-point ip))
            (if (vlax-property-available-p obj 'Rotation)
              (vla-put-Rotation obj newRot))
            (setq cnt (1+ cnt))))
        (setq i (1+ i))
      )
      (vla-EndUndoMark doc)
      (if (> cnt 0) (command "_.REGEN"))
      (princ (strcat "\n[TEXTFACEVIEW] Obrabotano: " (itoa cnt)
                     " / " (itoa (sslength ss))))
    )
    (princ "\n[FACEVIEW] Net tekstov.")
  )
  (princ)
)

(princ "\nTEXTFACEVIEW loaded. Type TEXTFACEVIEW")
(princ)