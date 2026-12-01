;;; ==========================================================================
;;; Command: REPLOT (Shortcut: REP)
;;; Repeats the exact last single plot using <Previous plot> settings.
;;; ==========================================================================
(defun c:REPLOT (/ cmdecho_old)
  (setq cmdecho_old (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; Check if in Model space or Paper space to feed the right -PLOT prompts
  (if (= (getvar "TILEMODE") 1)
    ;; Model Space sequence
    (command "_.-PLOT"
             "_No"              ; Detailed plot configuration? [Yes/No]
             ""                 ; Enter a layout name <Model>
             "<Previous plot>"  ; Enter a page setup name
             ""                 ; Enter an output device name
             "_No"              ; Write the plot to a file? [Yes/No]
             "_No"              ; Save changes to page setup? [Yes/No]
             "_Yes"             ; Proceed with plot? [Yes/No]
    )
    ;; Paper Space (Layout) sequence
    (command "_.-PLOT"
             "_No"              ; Detailed plot configuration? [Yes/No]
             ""                 ; Enter a layout name <Current>
             "<Previous plot>"  ; Enter a page setup name
             ""                 ; Enter an output device name
             "_No"              ; Save changes to page setup? [Yes/No]
             "_Yes"             ; Proceed with plot? [Yes/No]
    )
  )

  (setvar "CMDECHO" cmdecho_old)
  (princ "\nReplot completed using <Previous plot> settings.")
  (princ)
)

;; Shortcut for REPLOT
(defun c:REP () (c:REPLOT))


;;; ==========================================================================
;;; Command: REBATCHPLOT (Shortcut: REBP)
;;; Repeats the last batch plot using AutoCAD's last generated publish.dsd
;;; ==========================================================================
(defun c:REBATCHPLOT (/ temp_dir dsd_file filedia_old cmdecho_old)
  (setq temp_dir (getenv "TEMP"))
  (setq dsd_file (strcat temp_dir "\\publish.dsd"))

  (if (findfile dsd_file)
    (progn
      (setq filedia_old (getvar "FILEDIA"))
      (setq cmdecho_old (getvar "CMDECHO"))
      (setvar "FILEDIA" 0)
      (setvar "CMDECHO" 0)

      ;; Run -PUBLISH with the last auto-saved DSD file
      (command "_.-PUBLISH" dsd_file)

      (setvar "FILEDIA" filedia_old)
      (setvar "CMDECHO" cmdecho_old)
      (princ (strcat "\nBatch plot restarted from: " dsd_file))
    )
    (princ "\nError: No previous batch plot (publish.dsd) found in TEMP folder.")
  )
  (princ)
)

;; Shortcut for REBATCHPLOT
(defun c:REBP () (c:REBATCHPLOT))

(princ "\nLoaded: REPLOT (REP) and REBATCHPLOT (REBP).")
(princ)