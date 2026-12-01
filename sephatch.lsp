;;; ==========================================================================
;;; Command: SEPHATCH (Shortcut: SH)
;;; Separates a single multi-loop hatch object into individual hatch entities.
;;; Works reliably across islands, outer boundaries, and associative hatches.
;;; ==========================================================================
(defun c:SEPHATCH (/ ss i ent elist cmdecho_old hpsep_old)
  (setq cmdecho_old (getvar "CMDECHO"))
  (setq hpsep_old (getvar "HPSEPARATE"))
  (setvar "CMDECHO" 0)

  (princ "\nSelect hatch objects to separate: ")
  (if (setq ss (ssget '((0 . "HATCH"))))
    (progn
      ;; Ensure separate hatches mode is active
      (setvar "HPSEPARATE" 1)
      (setq i 0)

      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq elist (entget ent))

        ;; Check DXF code 91 (Number of boundary paths/loops)
        ;; Only process if the hatch actually contains more than 1 boundary loop
        (if (> (cdr (assoc 91 elist)) 1)
          (command "_.-HATCHEDIT" ent "_Separate" "")
        )

        (setq i (1+ i))
      )

      ;; Restore original system variables
      (setvar "HPSEPARATE" hpsep_old)
      (setvar "CMDECHO" cmdecho_old)
      (princ (strcat "\nProcessed " (itoa (sslength ss)) " hatch object(s)."))
    )
    (progn
      (setvar "CMDECHO" cmdecho_old)
      (princ "\nNo hatch objects selected.")
    )
  )
  (princ)
)

;; Shortcut command
(defun c:SH () (c:SEPHATCH))

(princ "\nLoaded: SEPHATCH (SH) - Separate multi-boundary hatches.")
(princ)