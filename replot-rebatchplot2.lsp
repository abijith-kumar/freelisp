;;; ==========================================================================
;;; Command: REPLOT (Shortcut: REP)
;;; Repeats the last single plot using <Previous plot> settings.
;;; Options: [Separate/Overwrite] -> Default is Separate (timestamped file).
;;; ==========================================================================
(defun c:REPLOT (/ cmdecho_old expert_old opt dwg_dir dwg_name lay_name ts base_path out_file)
  (setq cmdecho_old (getvar "CMDECHO"))
  (setq expert_old  (getvar "EXPERT"))
  (setvar "CMDECHO" 0)

  ;; Prompt user for file mode (Enter/Space defaults to Separate)
  (initget "Separate Overwrite")
  (setq opt (getkword "\nReplot file mode [Separate/Overwrite] <Separate>: "))
  (if (not opt) (setq opt "Separate"))

  ;; Build target file path in the current DWG's folder
  (setq dwg_dir  (getvar "DWGPREFIX"))
  (setq dwg_name (vl-filename-base (getvar "DWGNAME")))
  (setq lay_name (if (= (getvar "TILEMODE") 1) "Model" (getvar "CTAB")))
  (setq lay_name (vl-string-translate "\\/:*?\"<>|" "---------" lay_name))
  (setq base_path (strcat dwg_dir dwg_name "-" lay_name))

  (if (= opt "Separate")
    (progn
      (setq ts (menucmd "M=$(edtime,$(getvar,date),YYYYMODD_HHMMSS)"))
      (setq out_file (strcat base_path "_" ts))
    )
    (progn
      (setq out_file base_path)
      (setvar "EXPERT" 5)
    )
  )

  ;; Run -PLOT using <Previous plot>
  (if (= (getvar "TILEMODE") 1)
    (command "_.-PLOT"
             "_No"              ; Detailed plot configuration? [Yes/No]
             ""                 ; Enter a layout name <Model>
             "<Previous plot>"  ; Enter a page setup name
             ""                 ; Enter an output device name
             out_file           ; File name
             "_No"              ; Save changes to page setup? [Yes/No]
             "_Yes"             ; Proceed with plot? [Yes/No]
    )
    (command "_.-PLOT"
             "_No"              ; Detailed plot configuration? [Yes/No]
             ""                 ; Enter a layout name <Current>
             "<Previous plot>"  ; Enter a page setup name
             ""                 ; Enter an output device name
             out_file           ; File name
             "_No"              ; Save changes to page setup? [Yes/No]
             "_Yes"             ; Proceed with plot? [Yes/No]
    )
  )

  (setvar "EXPERT" expert_old)
  (setvar "CMDECHO" cmdecho_old)

  (princ (strcat "\nReplot completed (" opt "): " out_file))
  (princ)
)

;; Shortcut for REPLOT
(defun c:REP () (c:REPLOT))


;;; ==========================================================================
;;; Helper: Rewrites a DSD file to control Single vs Separate pages
;;;         and Separate (timestamped) vs Overwrite file naming.
;;; ==========================================================================
(defun _rebp-build-dsd (src_dsd dst_dsd page_mode file_mode ts / f_in f_out line val base_name ext)
  (setq f_in  (open src_dsd "r"))
  (setq f_out (open dst_dsd "w"))
  (if (and f_in f_out)
    (progn
      (while (setq line (read-line f_in))
        (cond
          ;; 1. Control Multi-sheet PDF vs Individual PDFs (Type=6 is multi-sheet, Type=5 is single-sheet)
          ((wcmatch (strcase line) "TYPE=*")
           (if (= page_mode "Single")
             (write-line "Type=6" f_out)
             (write-line "Type=5" f_out)
           )
          )
          ;; 2. Control Overwrite prompt inside DSD
          ((wcmatch (strcase line) "PROMPTFORNAME=*")
           (write-line "PromptForName=FALSE" f_out)
          )
          ;; 3. Timestamp the multi-sheet DWF/PDF output path if File Mode = Separate
          ((and (= file_mode "Separate")
                (or (wcmatch (strcase line) "DWF=*")
                    (wcmatch (strcase line) "OUT=*")))
           (setq val (substr line (+ 2 (vl-string-search "=" line))))
           (if (> (strlen val) 0)
             (progn
               (setq ext (vl-filename-extension val))
               (setq base_name (strcat (vl-filename-directory val) "\\" (vl-filename-base val)))
               (write-line (strcat (substr line 1 (1+ (vl-string-search "=" line))) base_name "_" ts ext) f_out)
             )
             (write-line line f_out)
           )
          )
          ;; 4. Timestamp individual sheet names when Page Mode = Separate and File Mode = Separate
          ((and (= page_mode "Separate")
                (= file_mode "Separate")
                (wcmatch (strcase line) "SHEET=*"))
           (write-line (strcat line "_" ts) f_out)
          )
          ;; Keep all other DSD settings intact
          (T
           (write-line line f_out)
          )
        )
      )
      (close f_in)
      (close f_out)
      T
    )
    nil
  )
)


;;; ==========================================================================
;;; Command: REBATCHPLOT (Shortcut: REBP)
;;; Repeats the last batch plot with options for:
;;;   1) Page mode: [Single/Separate]   -> Default: Single (all pages in one PDF)
;;;   2) File mode: [Separate/Overwrite] -> Default: Separate (timestamped file)
;;; ==========================================================================
(defun c:REBATCHPLOT (/ temp_dir src_dsd dst_dsd page_opt file_opt ts filedia_old cmdecho_old expert_old pubcoll_old)
  (setq temp_dir (getenv "TEMP"))
  (setq src_dsd  (strcat temp_dir "\\publish.dsd"))
  (setq dst_dsd  (strcat temp_dir "\\rebatchplot_run.dsd"))

  (if (findfile src_dsd)
    (progn
      ;; Prompt 1: All pages in one file (Single) vs Separate pages
      (initget "Single Separate")
      (setq page_opt (getkword "\nBatch page mode [Single/Separate] <Single>: "))
      (if (not page_opt) (setq page_opt "Single"))

      ;; Prompt 2: Separate timestamped file vs Overwrite existing
      (initget "Separate Overwrite")
      (setq file_opt (getkword "\nBatch file mode [Separate/Overwrite] <Separate>: "))
      (if (not file_opt) (setq file_opt "Separate"))

      (setq ts (menucmd "M=$(edtime,$(getvar,date),YYYYMODD_HHMMSS)"))

      (if (_rebp-build-dsd src_dsd dst_dsd page_opt file_opt ts)
        (progn
          (setq filedia_old (getvar "FILEDIA"))
          (setq cmdecho_old (getvar "CMDECHO"))
          (setq expert_old  (getvar "EXPERT"))
          (setq pubcoll_old (getvar "PUBLISHCOLLATE"))

          (setvar "FILEDIA" 0)
          (setvar "CMDECHO" 0)
          (if (= file_opt "Overwrite") (setvar "EXPERT" 5))
          ;; Sync PUBLISHCOLLATE with page_opt (1 = single combined file, 0 = separate files)
          (setvar "PUBLISHCOLLATE" (if (= page_opt "Single") 1 0))

          (command "_.-PUBLISH" dst_dsd)

          ;; Restore system variables
          (setvar "PUBLISHCOLLATE" pubcoll_old)
          (setvar "EXPERT" expert_old)
          (setvar "FILEDIA" filedia_old)
          (setvar "CMDECHO" cmdecho_old)

          (princ (strcat "\nBatch plot started (" page_opt " PDF | " file_opt " file)."))
        )
        (princ "\nError: Could not process publish.dsd.")
      )
    )
    (princ "\nError: No previous batch plot (publish.dsd) found in TEMP folder.")
  )
  (princ)
)

;; Shortcut for REBATCHPLOT
(defun c:REBP () (c:REBATCHPLOT))

(princ "\nLoaded: REPLOT (REP) and REBATCHPLOT (REBP).")
(princ)