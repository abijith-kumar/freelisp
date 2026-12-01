(defun c:dp (/ ss i obj opt)
  (vl-load-com)
  ;; Abold LSP
  ;; Initialize global variable for memory across sessions
  (if (not *dp-last-opt*) (setq *dp-last-opt* "Above"))

  (princ "\nSelect dimensions to modify: ")
  ;; Error Handling: Ensure a selection is made
  (if (setq ss (ssget '((0 . "DIMENSION"))))
    (progn
      (initget "Centered Above Outside JIS Below")
      (setq opt (getkword 
        (strcat "\nVertical Text Position [Centered/Above/Outside/JIS/Below] <" *dp-last-opt* ">: ")
      ))
      
      ;; If user presses Enter, use the last used option
      (if (not opt) (setq opt *dp-last-opt*) (setq *dp-last-opt* opt))

      ;; Map options to AutoCAD Constants
      (setq val (cond 
                  ((= opt "Centered") 0)
                  ((= opt "Above")    1)
                  ((= opt "Outside")  2)
                  ((= opt "JIS")      3)
                  ((= opt "Below")    4)
                ))

      ;; Process each dimension via VLA-Object
      (setq i 0)
      (repeat (sslength ss)
        (setq obj (vlax-ename->vla-object (ssname ss i)))
        
        ;; Use a 'vla-put' for more reliable property overriding
        (if (vlax-property-available-p obj 'VerticalTextPosition)
          (progn
            (vla-put-VerticalTextPosition obj val)
            (setq i (1+ i))
          )
        )
      )
      (princ (strcat "\nDone! " (itoa i) " dimensions set to " opt "."))
    )
    (princ "\nError: No dimensions selected or invalid selection.")
  )
  (princ)
)