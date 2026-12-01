(defun c:MDIM ( / loop state sub-loop sub-sel pt1 pt2 pt3 pt4 txt_pt room_name len1 len2 len1_str len2_str override1 override2 mtext_str mtext_ent ent edata obj size_inp align ins_unit scale_to_inches)
  (vl-load-com)

  ;; ==========================================
  ;; GLOBAL SETTINGS & INITIALIZATION
  ;; ==========================================
  (if (not *md_out_unit*) (setq *md_out_unit* "Feet"))       ; Default Output Unit
  (if (not *md_format*) (setq *md_format* 1))                ; Default Format
  (if (not *md_size*) (setq *md_size* (getvar "TEXTSIZE")))  ; Text Size
  (if (not *md_just*) (setq *md_just* "Center"))             ; Left, Center, Right
  (if (not *md_layer*) (setq *md_layer* (getvar "CLAYER")))  ; Current Layer
  (if (not *md_style*) (setq *md_style* (getvar "TEXTSTYLE"))); Current Text Style

  ;; Determine drawing's native unit multiplier to convert to inches
  (setq ins_unit (getvar "INSUNITS"))
  (setq scale_to_inches
    (cond
      ((= ins_unit 1) 1.0)            ;; Inches
      ((= ins_unit 2) 12.0)           ;; Feet
      ((= ins_unit 4) (/ 1.0 25.4))   ;; Millimeters
      ((= ins_unit 5) (/ 1.0 2.54))   ;; Centimeters
      ((= ins_unit 6) (/ 100.0 2.54)) ;; Meters
      (t 1.0)                         ;; Fallback
    )
  )

  ;; ==========================================
  ;; UNIVERSAL MATH & FORMATTING ENGINE
  ;; ==========================================
  (defun format-dist (raw_dist / dist_inch dist_out str)
    (setq dist_inch (* raw_dist scale_to_inches))
    
    (cond
      ;; --- IMPERIAL (FEET) OUTPUT ---
      ((= *md_out_unit* "Feet")
       (cond
         ((= *md_format* 1) (rtos dist_inch 4 0)) 
         ((= *md_format* 2) (strcat (rtos (/ dist_inch 12.0) 2 2) "ft"))
         ((= *md_format* 3) (rtos (/ dist_inch 12.0) 2 2))
         ((= *md_format* 4) ;; Hyphenated Arch (10-2)
          (setq str (rtos dist_inch 4 0))
          (setq str (vl-string-subst "-" "'-" str))
          (setq str (vl-string-subst "-" "'" str))
          (setq str (vl-string-subst "" "\"" str))
          str)
         (t (rtos dist_inch 4 0))
       )
      )
      
      ;; --- IMPERIAL (MILE) OUTPUT ---
      ((= *md_out_unit* "Mile")
       (setq dist_out (/ dist_inch 63360.0))
       (if (<= *md_format* 4) (setq *md_format* 5)) 
       (if (= *md_format* 5) 
         (strcat (rtos dist_out 2 2) "mi")
         (rtos dist_out 2 2)
       )
      )

      ;; --- IMPERIAL (YARD) OUTPUT ---
      ((= *md_out_unit* "Yard")
       (setq dist_out (/ dist_inch 36.0))
       (if (<= *md_format* 4) (setq *md_format* 5)) 
       (if (= *md_format* 5) 
         (strcat (rtos dist_out 2 2) "yd")
         (rtos dist_out 2 2)
       )
      )
      
      ;; --- METRIC (CM) OUTPUT ---
      ((= *md_out_unit* "Cm")
       (setq dist_out (* dist_inch 2.54))
       (if (<= *md_format* 4) (setq *md_format* 5)) 
       (if (= *md_format* 5) 
         (strcat (rtos dist_out 2 1) "cm")
         (rtos dist_out 2 1)
       )
      )
      
      ;; --- METRIC (MM) OUTPUT ---
      ((= *md_out_unit* "Mm")
       (setq dist_out (* dist_inch 25.4))
       (if (<= *md_format* 4) (setq *md_format* 5))
       (if (= *md_format* 5) 
         (strcat (rtos dist_out 2 0) "mm")
         (rtos dist_out 2 0)
       )
      )
      
      ;; --- METRIC (METER) OUTPUT ---
      ((= *md_out_unit* "Meter")
       (setq dist_out (* dist_inch 0.0254))
       (if (<= *md_format* 4) (setq *md_format* 5))
       (if (= *md_format* 5) 
         (strcat (rtos dist_out 2 2) "m")
         (rtos dist_out 2 2)
       )
      )

      ;; --- METRIC (KILOMETER) OUTPUT ---
      ((= *md_out_unit* "Km")
       (setq dist_out (* dist_inch 0.0000254))
       (if (<= *md_format* 4) (setq *md_format* 5))
       (if (= *md_format* 5) 
         (strcat (rtos dist_out 2 3) "km") ;; 3 decimal places for km
         (rtos dist_out 2 3)
       )
      )
    )
  )

  ;; ==========================================
  ;; MAIN COMMAND STATE MACHINE
  ;; ==========================================
  (setq state 1)
  (princ "\n=============================================")
  (princ "\n  Room Dimension Tool v4.2. Type 'MD' to run.")
  (princ "\n=============================================")

  (while (and (> state 0) (<= state 5))
    (cond
      
      ;; ----------------------------------------------------
      ;; 1. FIRST LINE OR OPTIONS MENU
      ;; ----------------------------------------------------
      ((= state 1)
       (initget "Unit Format Pick Text")
       (setq pt1 (getpoint (strcat "\nPick first point or [Unit/Format/Pick match/Text style] <Exit>: ")))
       
       (cond
         ((or (null pt1) (= pt1 "Exit")) 
          (setq state 0)
          (princ "\nCommand cancelled."))
         
         ;; ---- UNIT MENU ----
         ((= pt1 "Unit") 
          ;; Using miLe, mEter, and Km avoids shortcut key conflicts
          (initget "Feet Cm Mm mEter Km miLe Yard Back")
          (setq sub-sel (getkword (strcat "\n-- OUTPUT UNIT -- [Feet/Cm/Mm/mEter/Km/miLe/Yard/Back] <" *md_out_unit* ">: ")))
          (cond
            ((or (null sub-sel) (= sub-sel "Back")) nil)
            ((= sub-sel "mEter") (setq *md_out_unit* "Meter"))
            ((= sub-sel "miLe") (setq *md_out_unit* "Mile"))
            (t (setq *md_out_unit* sub-sel))
          )
          (setq state 1))

         ;; ---- FORMAT MENU ----
         ((= pt1 "Format") 
          (initget "1 2 3 4 5 6 Back")
          (princ "\n")
          (princ "\n--- FORMAT OPTIONS ---")
          (princ "\n 1 : Architectural   [ex: 10'-0\"]")
          (princ "\n 2 : Decimal Feet    [ex: 10.5ft ]")
          (princ "\n 3 : Decimal Only    [ex: 10.5   ]")
          (princ "\n 4 : Hyphenated      [ex: 10-2   ]")
          (princ "\n 5 : Metric/Dec + Suf[ex: 10cm/yd]")
          (princ "\n 6 : Metric/Dec Only [ex: 10     ]")
          (princ "\n----------------------")
          (setq sub-sel (getkword (strcat "\nSelect Format [1/2/3/4/5/6/Back] <" (itoa *md_format*) ">: ")))
          (if (and sub-sel (/= sub-sel "Back")) (setq *md_format* (atoi sub-sel)))
          (setq state 1))

         ;; ---- PICK MATCH MENU ----
         ((= pt1 "Pick") 
          (setq ent (car (entsel "\nSelect existing Text to match Style, Size, and Layer: ")))
          (if ent
            (progn
              (setq obj (vlax-ename->vla-object ent))
              (if (vlax-property-available-p obj 'TextString)
                (progn
                  (if (vlax-property-available-p obj 'Height) (setq *md_size* (vla-get-Height obj)))
                  (if (vlax-property-available-p obj 'Layer) (setq *md_layer* (vla-get-Layer obj)))
                  (if (vlax-property-available-p obj 'StyleName) (setq *md_style* (vla-get-StyleName obj)))
                  (princ (strcat "\nMatched! Size: " (rtos *md_size* 2 2) ", Style: '" *md_style* "', Layer: '" *md_layer* "'"))
                )
                (princ "\nError: Selected object is not text.")
              )
            )
          )
          (setq state 1))

         ;; ---- TEXT STYLE MENU ----
         ((= pt1 "Text") 
          (setq sub-loop t)
          (while sub-loop
            (initget "Style Size Justify Back")
            (setq sub-sel (getkword "\n-- TEXT OPTIONS -- [Style/Size/Justify/Back] <Back>: "))
            (cond
              ((or (null sub-sel) (= sub-sel "Back")) (setq sub-loop nil))
              ((= sub-sel "Style")
               (setq *md_style* (getstring (strcat "\nEnter Text Style name <" *md_style* ">: "))))
              ((= sub-sel "Size")
               (setq size_inp (getreal (strcat "\nSpecify text height <" (rtos *md_size* 2 2) ">: ")))
               (if (numberp size_inp) (setq *md_size* size_inp)))
              ((= sub-sel "Justify")
               (initget "Left Center Right")
               (setq *md_just* (cond ((getkword (strcat "\nText Justification [Left/Center/Right] <" *md_just* ">: "))) (*md_just*))))
            )
          )
          (setq state 1))

         ;; ---- POINT SELECTED -> DRAW LINE 1 ----
         ((listp pt1) 
          (setq pt2 (getpoint pt1 "\nPick second point of Line 1: "))
          (if pt2
            (progn
              (setq len1 (distance pt1 pt2))
              (setq len1_str (format-dist len1))
              (setq state 2)
            )
            (princ "\nInvalid point. Try again.")
          ))
       )
      )

      ;; ----------------------------------------------------
      ;; 2. OVERRIDE LINE 1
      ;; ----------------------------------------------------
      ((= state 2)
       (princ (strcat "\nConverted Line 1: " len1_str))
       (setq override1 (getstring "\nType new value or <Press Space to continue>: "))
       (if (/= override1 "") (setq len1_str override1))
       (setq state 3)
      )

      ;; ----------------------------------------------------
      ;; 3. SECOND LINE
      ;; ----------------------------------------------------
      ((= state 3)
       (setq pt3 (getpoint "\nPick first point of Line 2 <Back>: "))
       (if (null pt3)
         (setq state 1)
         (progn
           (setq pt4 (getpoint pt3 "\nPick second point of Line 2: "))
           (if pt4
             (progn
               (setq len2 (distance pt3 pt4))
               (setq len2_str (format-dist len2))
               (setq state 4)
             )
             (princ "\nInvalid point. Try again.")
           )
         )
       )
      )

      ;; ----------------------------------------------------
      ;; 4. OVERRIDE LINE 2
      ;; ----------------------------------------------------
      ((= state 4)
       (princ (strcat "\nConverted Line 2: " len2_str))
       (setq override2 (getstring "\nType new value or <Press Space to continue>: "))
       (if (/= override2 "") (setq len2_str override2))
       (setq state 5)
      )

      ;; ----------------------------------------------------
      ;; 5. TITLE & FINAL PLACEMENT
      ;; ----------------------------------------------------
      ((= state 5)
       (setq room_name (getstring t "\nType Room Name (Title) or <Press Enter for None>: "))
       
       (setq txt_pt (getpoint "\nPick insertion point for text <Back>: "))
       (if (null txt_pt)
         (setq state 3)
         (progn
           
           ;; CHECK: If no Room Name was typed, don't create a blank line on top
           (if (= room_name "")
             (setq mtext_str (strcat len1_str "X" len2_str))
             (setq mtext_str (strcat room_name "\\P" len1_str "X" len2_str))
           )
           
           (setq align 
             (cond 
               ((= *md_just* "Center") 5) ;; Middle Center
               ((= *md_just* "Right") 6)  ;; Middle Right
               (t 4)                      ;; Middle Left
             )
           )

           (setq mtext_ent
             (vl-remove-if 'null
               (list
                 '(0 . "MTEXT")
                 '(100 . "AcDbEntity")
                 (cons 8 *md_layer*)
                 '(100 . "AcDbMText")
                 (cons 10 txt_pt)
                 (cons 1 mtext_str)
                 (cons 7 *md_style*)
                 (cons 71 align) 
                 (cons 40 *md_size*)
               )
             )
           )
           (entmake mtext_ent)
           (princ "\nDimension successfully created!")
           (setq state 6) ;; End Loop
         )
       )
      )
    )
  )
  (princ)
)

(defun c:MD () (c:MDIM))
(princ)