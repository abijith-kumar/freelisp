(defun c:cplayout ( / currentLyt targetLyt numCopies )
  ;; 1. Get the name of the current active layout
  (setq currentLyt (getvar "CTAB"))
  
  ;; 2. Prompt for the layout name. (getstring t) allows spaces in the layout name.
  (setq targetLyt (getstring t (strcat "\nEnter layout to copy <" currentLyt ">: ")))
  
  ;; If the user just hits Enter, the string is empty. Revert to the default.
  (if (= targetLyt "")
    (setq targetLyt currentLyt)
  )
  
  ;; 3. Prompt for the number of copies to make
  (setq numCopies (getint "\nEnter number of copies <1>: "))
  
  ;; If the user hits Enter without typing a number, it returns nil. Default to 1.
  (if (null numCopies)
    (setq numCopies 1)
  )
  
  ;; 4. Execute the copy loop
  (if (> numCopies 0)
    (progn
      (setvar "CMDECHO" 0) ; Temporarily hide command line spam
      
      ;; Loop the command based on the user's number
      (repeat numCopies
        (command "._layout" "_c" targetLyt "")
      )
      
      (setvar "CMDECHO" 1) ; Restore command line visibility
      (princ (strcat "\nSuccessfully created " (itoa numCopies) " copies of '" targetLyt "'."))
    )
    (princ "\nNumber of copies must be greater than 0.")
  )
  
  (princ) ; Exit the function quietly without returning the last evaluation
)

;; Define the 'cpl' alias to trigger the main command
(defun c:cpl ()
  (c:cplayout)
  (princ)
)