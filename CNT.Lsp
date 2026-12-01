(vl-load-com)

;;; --- GLOBAL CONFIGS ---
(if (not *cnt-val*) (setq *cnt-val* 1))              ; Current/Start Number
(if (not *cnt-step*) (setq *cnt-step* 1))            ; Iteration Step
(if (not *cnt-end*) (setq *cnt-end* 0))              ; End limit (0 = infinite)
(if (not *cnt-size*) (setq *cnt-size* (getvar "TEXTSIZE"))) ; Text Size
(if (not *cnt-just*) (setq *cnt-just* "Center"))     ; Left, Center, Right
(if (not *cnt-pref*) (setq *cnt-pref* ""))           ; Prefix string
(if (not *cnt-suff*) (setq *cnt-suff* ""))           ; Suffix string
(if (not *cnt-bnd*) (setq *cnt-bnd* "None"))         ; None, Circle, Square
(if (not *cnt-layer*) (setq *cnt-layer* (getvar "CLAYER"))) ; Current Layer
(if (not *cnt-style*) (setq *cnt-style* (getvar "TEXTSTYLE"))) ; Current Text Style
(setq *cnt-last-pt* nil)                             ; Stores previous click

(defun c:CNT ( / loop doc mspace pt sub-loop sub-sel in_pref in_suff txt_str txt_obj minPt maxPt pt1 pt2 center pad p1 p2 p3 p4 rad size_inp text_sel prompt_str obj align)
  
  ;; Setup Document and Space
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq mspace (if (= (vla-get-ActiveSpace doc) 1) (vla-get-ModelSpace doc) (vla-get-PaperSpace doc)))

  (setvar "CMDECHO" 0)
  (setq loop T)
  (setq *cnt-last-pt* nil) ; Reset base point on new command run

  (princ "\n=============================================")
  (princ "\n  Pro Click Counter v7 Loaded. Type 'CNT'")
  (princ "\n=============================================")

  (while loop
    ;; Generate preview string for the counter
    (setq txt_str (strcat *cnt-pref* (itoa *cnt-val*) *cnt-suff*))

    ;; Main Menu Prompt 
    (setq prompt_str (strcat "\nPick point for [" txt_str "] or [Text/Iteration/X-prefix/Boundary/Reset/Pick/Exit] <Exit>: "))
    
    (initget "Text Iteration Xprefix Boundary Reset Pick Exit")
    
    ;; Rubber-band line for F8 tracking
    (if *cnt-last-pt*
      (setq pt (getpoint *cnt-last-pt* prompt_str))
      (setq pt (getpoint prompt_str))
    )

    (cond
      ;; 1. Exit
      ((or (null pt) (= pt "Exit"))
       (setq loop nil)
      )

      ;; 2. RESET
      ((= pt "Reset")
       (setq *cnt-val* 1)
       (princ "\nIteration counter has been reset to 1.")
      )

      ;; 3. PICK (Matches Size, Style, and Layer - ignores Text Value)
      ((= pt "Pick")
       (setq text_sel (entsel "\nSelect existing Text to match Size, Style, and Layer: "))
       (if text_sel
         (progn
           (setq obj (vlax-ename->vla-object (car text_sel)))
           (if (vlax-property-available-p obj 'TextString)
             (progn
               ;; Match Height
               (if (vlax-property-available-p obj 'Height)
                 (setq *cnt-size* (vla-get-Height obj))
               )
               ;; Match Layer
               (if (vlax-property-available-p obj 'Layer)
                 (setq *cnt-layer* (vla-get-Layer obj))
               )
               ;; Match Style
               (if (vlax-property-available-p obj 'StyleName)
                 (setq *cnt-style* (vla-get-StyleName obj))
               )
               ;; Match Justification
               (if (vlax-property-available-p obj 'Alignment)
                 (progn
                   (setq align (vla-get-Alignment obj))
                   (cond
                     ((or (= align 1) (= align 4)) (setq *cnt-just* "Center"))
                     ((= align 2) (setq *cnt-just* "Right"))
                     (T (setq *cnt-just* "Left"))
                   )
                 )
               )
               (princ (strcat "\nMatched! Size: " (rtos *cnt-size* 2 2) ", Style: '" *cnt-style* "', Layer: '" *cnt-layer* "'"))
             )
             (princ "\nError: The selected object is not a text entity.")
           )
         )
       )
      )

      ;; 4. TEXT OPTIONS
      ((= pt "Text")
       (setq sub-loop T)
       (while sub-loop
         (initget "Size Justify Back")
         (setq sub-sel (getkword "\n-- TEXT OPTIONS -- [Size/Justify/Back] <Back>: "))
         (cond
           ((or (null sub-sel) (= sub-sel "Back")) (setq sub-loop nil))
           
           ((= sub-sel "Size")
            (initget "Pick")
            (setq size_inp (getreal (strcat "\nSpecify text height or [Pick to match] <" (rtos *cnt-size* 2 2) ">: ")))
            (cond
              ((= size_inp "Pick")
               (setq text_sel (entsel "\nSelect existing Text to match height: "))
               (if (and text_sel (vlax-property-available-p (vlax-ename->vla-object (car text_sel)) 'Height))
                 (setq *cnt-size* (vla-get-Height (vlax-ename->vla-object (car text_sel))))
               )
              )
              ((numberp size_inp) (setq *cnt-size* size_inp))
            )
           )
           
           ((= sub-sel "Justify")
            (initget "Left Center Right")
            (setq *cnt-just* (cond ((getkword (strcat "\nText Justification [Left/Center/Right] <" *cnt-just* ">: "))) (*cnt-just*))))
         )
       )
      )

      ;; 5. ITERATION OPTIONS
      ((= pt "Iteration")
       (setq sub-loop T)
       (while sub-loop
         (initget "Start End Step Back")
         (setq sub-sel (getkword "\n-- ITERATION OPTIONS -- [Start/End/Step/Back] <Back>: "))
         (cond
           ((or (null sub-sel) (= sub-sel "Back")) (setq sub-loop nil))
           ((= sub-sel "Start")
            (setq *cnt-val* (cond ((getint (strcat "\nSet Starting Number <" (itoa *cnt-val*) ">: "))) (*cnt-val*))))
           ((= sub-sel "End")
            (setq *cnt-end* (cond ((getint (strcat "\nSet Ending Limit (Type 0 for Infinite) <" (itoa *cnt-end*) ">: "))) (*cnt-end*))))
           ((= sub-sel "Step")
            (setq *cnt-step* (cond ((getint (strcat "\nSet Iteration Step (Count by X) <" (itoa *cnt-step*) ">: "))) (*cnt-step*))))
         )
       )
      )

      ;; 6. X-PREFIX (LABELS)
      ((= pt "Xprefix")
       (setq sub-loop T)
       (while sub-loop
         (initget "Prefix Suffix Back")
         (setq sub-sel (getkword "\n-- LABELS -- [Prefix/Suffix/Back] <Back>: "))
         (cond
           ((or (null sub-sel) (= sub-sel "Back")) (setq sub-loop nil))
           
           ((= sub-sel "Prefix")
            (setq in_pref (getstring T (strcat "\nType Prefix with spaces [Press ENTER to finish] (Type 'CLEAR' to remove) <" *cnt-pref* ">: ")))
            (cond ((= (strcase in_pref) "CLEAR") (setq *cnt-pref* "")) ((/= in_pref "") (setq *cnt-pref* in_pref))))
           
           ((= sub-sel "Suffix")
            (setq in_suff (getstring T (strcat "\nType Suffix with spaces [Press ENTER to finish] (Type 'CLEAR' to remove) <" *cnt-suff* ">: ")))
            (cond ((= (strcase in_suff) "CLEAR") (setq *cnt-suff* "")) ((/= in_suff "") (setq *cnt-suff* in_suff))))
         )
       )
      )

      ;; 7. BOUNDARY OPTION
      ((= pt "Boundary")
       (initget "None Circle Square")
       (setq *cnt-bnd* (cond ((getkword (strcat "\nBoundary Shape [None/Circle/Square] <" *cnt-bnd* ">: "))) (*cnt-bnd*)))
      )

      ;; 8. ACTION: Point Clicked -> Place Text & Boundary
      ((listp pt)
       
       (setq *cnt-last-pt* pt)

       (if (and (> *cnt-end* 0) (> *cnt-val* *cnt-end*))
         (princ (strcat "\nTarget end limit (" (itoa *cnt-end*) ") has been reached. Please adjust Iteration Start or End."))
         
         (progn
           ;; Create Text Object
           (setq txt_obj (vla-AddText mspace txt_str (vlax-3d-point pt) *cnt-size*))
           
           ;; Apply Matched Style and Layer
           (vla-put-Layer txt_obj *cnt-layer*)
           (vla-put-StyleName txt_obj *cnt-style*)

           ;; Apply Justification
           (cond
             ((= *cnt-just* "Center")
              (vla-put-Alignment txt_obj acAlignmentMiddle)
              (vla-put-TextAlignmentPoint txt_obj (vlax-3d-point pt))
             )
             ((= *cnt-just* "Right")
              (vla-put-Alignment txt_obj acAlignmentRight)
              (vla-put-TextAlignmentPoint txt_obj (vlax-3d-point pt))
             )
             (T ; Left (Default)
              (vla-put-Alignment txt_obj acAlignmentLeft)
             )
           )

           ;; Draw Boundary
           (if (not (= *cnt-bnd* "None"))
             (progn
               (vla-GetBoundingBox txt_obj 'minPt 'maxPt)
               (setq pt1 (vlax-safearray->list minPt))
               (setq pt2 (vlax-safearray->list maxPt))
               
               (setq center (mapcar '(lambda (a b) (/ (+ a b) 2.0)) pt1 pt2))
               (setq pad (* *cnt-size* 0.4)) 
               
               ;; Square
               (if (= *cnt-bnd* "Square")
                 (progn
                   (setq p1 (list (- (car pt1) pad) (- (cadr pt1) pad)))
                   (setq p2 (list (+ (car pt2) pad) (- (cadr pt1) pad)))
                   (setq p3 (list (+ (car pt2) pad) (+ (cadr pt2) pad)))
                   (setq p4 (list (- (car pt1) pad) (+ (cadr pt2) pad)))
                   (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 *cnt-layer*) '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
                                  (cons 10 p1) (cons 10 p2) (cons 10 p3) (cons 10 p4)))
                 )
               )

               ;; Circle
               (if (= *cnt-bnd* "Circle")
                 (progn
                   (setq rad (distance center (list (car pt2) (cadr pt2))))
                   (setq rad (+ rad (* pad 0.5)))
                   (entmake (list '(0 . "CIRCLE") (cons 8 *cnt-layer*) (cons 10 center) (cons 40 rad)))
                 )
               )
             )
           )

           ;; Increment the Counter
           (setq *cnt-val* (+ *cnt-val* *cnt-step*))
         )
       )
      )
    )
  )
  (setvar "CMDECHO" 1)
  (princ)
)
(princ)