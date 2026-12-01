(vl-load-com)

;;; --- GLOBAL CONFIGS ---
(if (not *dda-size*) (setq *dda-size* (getvar "TEXTSIZE")))
(if (not *dda-unit*) (setq *dda-unit* "Sqft"))      ; Sqft, Sqm, Sqyd, Acres, Hectares, All
(if (not *dda-format*) (setq *dda-format* "Long"))  ; Value, Short, Long
(if (not *dda-prec*) (setq *dda-prec* 2))           ; Decimal Precision (Default: 2)
(if (not *dda-mode*) (setq *dda-mode* "Object"))    ; Object, Boundary, Hatch, Polyline
(if (not *dda-keep-bnd*) (setq *dda-keep-bnd* "Yes")) ; Keep Boundary: Yes, No
(if (not *dda-round*) (setq *dda-round* "None"))    ; None, Nearest, Up, Down

(defun c:ATX ( / loop sel pt area_val ins_val base_unit sqft sqmtr sqyds acres hecta val val_str out_txt doc mspace mtext size_inp text_sel text_obj bnd edit-loop ed-sel display-prec safe-round vla_obj bnd_last)
  
  ;; Setup Document and Space
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq mspace (if (= (vla-get-ActiveSpace doc) 1) (vla-get-ModelSpace doc) (vla-get-PaperSpace doc)))

  ;; Float-Safe Rounding Function (Prevents 32-bit integer overflow on large areas)
  (defun safe-round (v m / rv)
    (setq rv (rem v 1.0))
    (cond
      ((= m "None") v)
      ((= m "Nearest") (if (>= rv 0.5) (- (+ v 1.0) rv) (- v rv)))
      ((= m "Up") (if (> rv 0.0) (- (+ v 1.0) rv) v))
      ((= m "Down") (- v rv))
      (T v)
    )
  )

  (setvar "CMDECHO" 0)
  (setq loop T)

  (while loop
    ;; Main Menu changes based on active Mode
    (initget "Mode Edit Pick Exit")
    (cond
      ((= *dda-mode* "Object") (setq sel (entsel "\nSelect Object or [Mode/Edit configs/Pick text size/Exit] <Exit>: ")))
      ((= *dda-mode* "Boundary") (setq sel (getpoint "\nPick internal point for Boundary or [Mode/Edit configs/Pick text size/Exit] <Exit>: ")))
      ((= *dda-mode* "Hatch") (setq sel (entsel "\nSelect Hatch or [Mode/Edit configs/Pick text size/Exit] <Exit>: ")))
      ((= *dda-mode* "Polyline") (setq sel (getpoint "\nSpecify start point to draw Polyline or [Mode/Edit configs/Pick text size/Exit] <Exit>: ")))
    )

    (cond
      ;; 1. Exit
      ((or (null sel) (= sel "Exit")) 
       (setq loop nil)
      )

      ;; 2. Toggle Mode (Object vs Boundary vs Hatch vs Polyline)
      ((= sel "Mode")
       (initget "Object Boundary Hatch Polyline")
       (setq *dda-mode* (cond ((getkword (strcat "\nSelect Area Mode [Object/Boundary/Hatch/Polyline] <" *dda-mode* ">: "))) (*dda-mode*)))
      )

      ;; 3. Pick Text Size from Main Menu
      ((= sel "Pick")
       (setq text_sel (entsel "\nSelect existing Text to match height: "))
       (if (and text_sel (vlax-property-available-p (vlax-ename->vla-object (car text_sel)) 'Height))
         (progn
           (setq *dda-size* (vla-get-Height (vlax-ename->vla-object (car text_sel))))
           (princ (strcat "\nText size updated to: " (rtos *dda-size* 2 2)))
         )
         (princ "\nInvalid selection. Size unchanged.")
       )
      )

      ;; 4. Edit Configs Sub-Menu
      ((= sel "Edit")
       (setq edit-loop T)
       (while edit-loop
         (initget "Unit Size Format Precision KeepBoundary Rounding Back")
         (setq ed-sel (getkword (strcat "\n--- CONFIGS --- [Unit/Size/Format/Precision/Rounding/KeepBoundary/Back] <Back>: ")))
         
         (cond
           ;; Back to Main Menu
           ((or (null ed-sel) (= ed-sel "Back")) 
            (setq edit-loop nil)
           )
           ;; Size
           ((= ed-sel "Size")
            (initget "Pick")
            (setq size_inp (getreal (strcat "\nSpecify text size or [Pick to match] <" (rtos *dda-size* 2 2) ">: ")))
            (cond
              ((= size_inp "Pick")
               (setq text_sel (entsel "\nSelect existing Text to match height: "))
               (if (and text_sel (vlax-property-available-p (vlax-ename->vla-object (car text_sel)) 'Height))
                 (setq *dda-size* (vla-get-Height (vlax-ename->vla-object (car text_sel))))
               )
              )
              ((numberp size_inp) (setq *dda-size* size_inp))
            )
           )
           ;; Unit
           ((= ed-sel "Unit")
            (initget "Sqft Sqm Sqyd Acres Hectares All")
            (setq *dda-unit* (cond ((getkword (strcat "\nTarget Unit [Sqft/Sqm/Sqyd/Acres/Hectares/All] <" *dda-unit* ">: "))) (*dda-unit*)))
           )
           ;; Format
           ((= ed-sel "Format")
            (initget "Value Short Long")
            (setq *dda-format* (cond ((getkword (strcat "\nText Format [Value/Short/Long] <" *dda-format* ">: "))) (*dda-format*)))
           )
           ;; Precision
           ((= ed-sel "Precision")
            (setq *dda-prec* (cond ((getint (strcat "\nNumber of decimal places <" (itoa *dda-prec*) ">: "))) (*dda-prec*)))
           )
           ;; Rounding
           ((= ed-sel "Rounding")
            (initget "None Nearest Up Down")
            (setq *dda-round* (cond ((getkword (strcat "\nRounding method [None/Nearest/Up/Down] <" *dda-round* ">: "))) (*dda-round*)))
           )
           ;; Keep Boundary Toggle
           ((= ed-sel "KeepBoundary")
            (initget "Yes No")
            (setq *dda-keep-bnd* (cond ((getkword (strcat "\nKeep generated/drawn boundary? [Yes/No] <" *dda-keep-bnd* ">: "))) (*dda-keep-bnd*)))
           )
         )
       )
      )

      ;; 5. Action: Calculate Area based on Mode
      ((listp sel)
        (setq area_val nil)
        
        (cond
          ;; Object Mode
          ((= *dda-mode* "Object")
            (command "._AREA" "_O" (car sel))
            (setq area_val (getvar "AREA"))
          )

          ;; Boundary Mode
          ((= *dda-mode* "Boundary")
            (setq bnd (bpoly sel))
            (if bnd
              (progn
                (command "._AREA" "_O" bnd)
                (setq area_val (getvar "AREA"))
                (if (= *dda-keep-bnd* "No")
                  (progn
                    (entdel bnd)
                    (princ "\nBoundary created and deleted successfully.")
                  )
                  (princ "\nBoundary created and retained successfully.")
                )
              )
              (princ "\nError: Valid enclosed boundary not found. Ensure the area is closed.")
            )
          )

          ;; Hatch Mode
          ((= *dda-mode* "Hatch")
            (setq vla_obj (vlax-ename->vla-object (car sel)))
            (if (and (vlax-property-available-p vla_obj 'ObjectName) 
                     (= (vla-get-ObjectName vla_obj) "AcDbHatch")
                     (vlax-property-available-p vla_obj 'Area))
              (setq area_val (vla-get-Area vla_obj))
              (princ "\nError: Selected object is not a valid Hatch or cannot compute area.")
            )
          )

          ;; Polyline Mode (Draw)
          ((= *dda-mode* "Polyline")
            (setq bnd_last (entlast))
            (command "._PLINE" sel)
            ;; Wait for user to finish drawing the polyline
            (while (> (getvar "CMDACTIVE") 0) (command PAUSE))
            (setq bnd (entlast))
            
            (if (not (equal bnd bnd_last))
              (progn
                (command "._AREA" "_O" bnd)
                (setq area_val (getvar "AREA"))
                (if (= *dda-keep-bnd* "No")
                  (progn
                    (entdel bnd)
                    (princ "\nPolyline created and deleted successfully.")
                  )
                  (princ "\nPolyline created and retained successfully.")
                )
              )
              (princ "\nError: Polyline creation cancelled or invalid.")
            )
          )
        )

        ;; If Area is found, process math and text
        (if area_val
          (progn
            ;; Auto-detect base unit
            (setq ins_val (getvar "INSUNITS"))
            (setq base_unit 
              (cond 
                ((= ins_val 1) "Inches")
                ((= ins_val 2) "Feet")
                ((= ins_val 4) "Millimeters")
                ((= ins_val 5) "Centimeters")
                ((= ins_val 6) "Meters")
                (T (if (= (getvar "MEASUREMENT") 0) "Inches" "Millimeters"))
              )
            )

            ;; Calculate Master Base (Square Feet)
            (setq SQFT 
              (cond 
                ((= base_unit "Inches") (/ area_val 144.0))
                ((= base_unit "Feet") area_val)
                ((= base_unit "Millimeters") (/ area_val 92903.04))
                ((= base_unit "Centimeters") (/ area_val 929.0304))
                ((= base_unit "Meters") (* area_val 10.7639104))
              )
            )

            ;; Convert to Target Units
            (setq SQMTR (cvunit SQFT "sq feet" "sq meter"))
            (setq SQYDS (cvunit SQFT "sq feet" "sq yard"))
            (setq ACRES (cvunit SQFT "sq feet" "acres"))
            (setq HECTA (cvunit SQFT "sq feet" "hectare"))

            ;; Apply selected rounding method
            (setq SQFT  (safe-round SQFT  *dda-round*))
            (setq SQMTR (safe-round SQMTR *dda-round*))
            (setq SQYDS (safe-round SQYDS *dda-round*))
            (setq ACRES (safe-round ACRES *dda-round*))
            (setq HECTA (safe-round HECTA *dda-round*))

            ;; Determine output precision (force 0 if rounded to whole number)
            (setq display-prec (if (= *dda-round* "None") *dda-prec* 0))

            ;; Format Final String
            (if (= *dda-unit* "All")
              (setq out_txt 
                (strcat "{\\LArea Summary (" base_unit " Base)}\\P" 
                        "Square Feet = " (rtos SQFT 2 display-prec) "\\P" 
                        "Square Meters = " (rtos SQMTR 2 display-prec) "\\P" 
                        "Square Yards = " (rtos SQYDS 2 display-prec) "\\P" 
                        "Acres = " (rtos ACRES 2 display-prec) "\\P" 
                        "Hectares = " (rtos HECTA 2 display-prec))
              )
              (progn
                (setq val 
                  (cond
                    ((= *dda-unit* "Sqft") SQFT)
                    ((= *dda-unit* "Sqm") SQMTR)
                    ((= *dda-unit* "Sqyd") SQYDS)
                    ((= *dda-unit* "Acres") ACRES)
                    ((= *dda-unit* "Hectares") HECTA)
                  )
                )
                (setq val_str (rtos val 2 display-prec))
                (setq out_txt
                  (cond
                    ((= *dda-format* "Value") val_str)
                    ((= *dda-format* "Short")
                     (strcat val_str " " (cond ((= *dda-unit* "Sqft") "SFT") ((= *dda-unit* "Sqm") "SQM") ((= *dda-unit* "Sqyd") "SYD") ((= *dda-unit* "Acres") "AC") ((= *dda-unit* "Hectares") "HA"))))
                    ((= *dda-format* "Long")
                     (strcat val_str " " (cond ((= *dda-unit* "Sqft") "Sq.Ft") ((= *dda-unit* "Sqm") "Sq.Meters") ((= *dda-unit* "Sqyd") "Sq.Yards") ((= *dda-unit* "Acres") "Acres") ((= *dda-unit* "Hectares") "Hectares"))))
                  )
                )
              )
            )

            ;; Prompt and Place Text
            (setq pt (getpoint "\nSelect point to place text: "))
            (if pt
              (progn
                (setq mtext (vla-AddMText mspace (vlax-3d-point pt) 0.0 out_txt))
                (vla-put-Height mtext *dda-size*)
                (princ (strcat "\nText placed: " out_txt))
              )
              (princ "\nNo point selected. Text placement cancelled.")
            )
          )
        )
      )
    )
  )
  (setvar "CMDECHO" 1)
  (princ)
)

(princ "\n=============================================")
(princ "\n  Abold-ATX LISP Loaded!")
(princ "\n  Type 'ATX' to run the command.")
(princ "\n=============================================")
(princ)