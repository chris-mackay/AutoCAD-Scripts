;; =====================================================================
;; CheckRevitExport.lsp
;;
;; Detects evidence that the current DWG was exported from Revit.
;;
;; Command:
;;     CHECKREVIT
;;
;; Primary detection:
;;     1. REVIT registered application exists in APPID table
;;     2. Drawing entities contain XData registered to REVIT
;;
;; Classification:
;;
;;     STRONG EVIDENCE
;;         REVIT APPID exists AND entities contain REVIT XData
;;
;;     POSSIBLE REVIT ASSOCIATION
;;         REVIT APPID exists but no current entities contain REVIT XData
;;
;;     REVIT XDATA DETECTED
;;         REVIT XData exists even though APPID lookup did not find REVIT
;;
;;     NO REVIT EXPORT EVIDENCE DETECTED
;;         Neither condition exists
;;
;; IMPORTANT:
;; Absence of these markers does NOT prove the drawing was never
;; exported from Revit. Metadata may have been removed/purged or the
;; drawing may have been processed after export.
;; =====================================================================

(vl-load-com)


;; =====================================================================
;; Utility Functions
;; =====================================================================

(defun CR:PrintHeader (text)
  (princ "\n")
  (princ "\n------------------------------------------------------------")
  (princ (strcat "\n" text))
  (princ "\n------------------------------------------------------------")
)


(defun CR:Percent (part total / value)
  (if (> total 0)
    (progn
      (setq value
        (* 100.0 (/ (float part) (float total)))
      )
      (rtos value 2 2)
    )
    "0.00"
  )
)


;; =====================================================================
;; Test whether REVIT exists in APPID table
;; =====================================================================

(defun CR:HasRevitAppID (/ result)

  (setq result
    (tblsearch "APPID" "REVIT")
  )

  (if result
    T
    nil
  )
)


;; =====================================================================
;; Get REVIT XData from an entity
;;
;; Returns the -3 group if REVIT XData exists.
;; Otherwise returns NIL.
;; =====================================================================

(defun CR:GetRevitXData (ent / data item found)

  ;; Ask entget specifically for REVIT XData

  (setq data
    (entget ent '("REVIT"))
  )

  (setq found nil)

  (foreach item data

    (if (= (car item) -3)
      (setq found item)
    )

  )

  found
)


;; =====================================================================
;; Association-list counter
;;
;; Example:
;;     (CR:IncrementType "LINE" list)
;;
;; Produces:
;;     (("LINE" . 10)
;;      ("INSERT" . 5))
;; =====================================================================

(defun CR:IncrementType (name lst / existing)

  (setq existing
    (assoc name lst)
  )

  (if existing

    (subst
      (cons name (1+ (cdr existing)))
      existing
      lst
    )

    (cons
      (cons name 1)
      lst
    )
  )
)


;; =====================================================================
;; Analyze REVIT XData
;; =====================================================================

(defun CR:AnalyzeRevitXData
  (/ ss i ent edata entType xdata
     totalEntities revitEntities typeCounts
     sampleEntity sampleType sampleXData)

  (CR:PrintHeader "REVIT XDATA ANALYSIS")

  (setq totalEntities 0)
  (setq revitEntities 0)
  (setq typeCounts '())

  (setq sampleEntity nil)
  (setq sampleType nil)
  (setq sampleXData nil)

  ;; -------------------------------------------------------------
  ;; Get all graphical entities
  ;; -------------------------------------------------------------

  (setq ss
    (ssget "_X")
  )

  (if ss

    (progn

      (setq i 0)

      (while (< i (sslength ss))

        (setq ent
          (ssname ss i)
        )

        (setq totalEntities
          (1+ totalEntities)
        )

        ;; Get basic entity data

        (setq edata
          (entget ent)
        )

        (setq entType
          (cdr (assoc 0 edata))
        )

        ;; Check specifically for REVIT XData

        (setq xdata
          (CR:GetRevitXData ent)
        )

        (if xdata

          (progn

            (setq revitEntities
              (1+ revitEntities)
            )

            ;; Count entity type

            (if entType

              (setq typeCounts
                (CR:IncrementType
                  entType
                  typeCounts
                )
              )

            )

            ;; Store first sample

            (if (not sampleEntity)

              (progn

                (setq sampleEntity ent)
                (setq sampleType entType)
                (setq sampleXData xdata)

              )

            )

          )

        )

        (setq i
          (1+ i)
        )

      )

    )

  )


  ;; -------------------------------------------------------------
  ;; Print results
  ;; -------------------------------------------------------------

  (princ
    (strcat
      "\nTotal graphical entities: "
      (itoa totalEntities)
    )
  )

  (princ
    (strcat
      "\nEntities with REVIT XData: "
      (itoa revitEntities)
    )
  )

  (princ
    (strcat
      "\nPercentage with REVIT XData: "
      (CR:Percent revitEntities totalEntities)
      "%"
    )
  )


  ;; -------------------------------------------------------------
  ;; Entity type breakdown
  ;; -------------------------------------------------------------

  (if typeCounts

    (progn

      (princ "\n")
      (princ "\nREVIT XData entity types:")

      (foreach item
        (vl-sort
          typeCounts
          '(lambda (a b)
             (> (cdr a) (cdr b))
           )
        )

        (princ
          (strcat
            "\n  "
            (car item)
            ": "
            (itoa (cdr item))
          )
        )

      )

    )

    (progn

      (princ "\n")
      (princ "\nNo entities containing REVIT XData were found.")

    )

  )


  ;; -------------------------------------------------------------
  ;; Sample REVIT XData
  ;; -------------------------------------------------------------

  (if sampleEntity

    (progn

      (princ "\n")
      (princ "\nSample entity containing REVIT XData:")

      (princ
        (strcat
          "\n  Handle: "
          (cdr (assoc 5 (entget sampleEntity)))
        )
      )

      (princ
        (strcat
          "\n  Entity type: "
          sampleType
        )
      )

      (princ "\n")
      (princ "\n  Raw REVIT XData:")

      (princ "\n  ")
      (prin1 sampleXData)

    )

  )


  ;; -------------------------------------------------------------
  ;; Return information to main command
  ;; -------------------------------------------------------------

  (list
    totalEntities
    revitEntities
    typeCounts
  )
)


;; =====================================================================
;; List registered applications for diagnostic purposes
;; =====================================================================

(defun CR:ListRegApps (/ rec name count)

  (CR:PrintHeader "REGISTERED APPLICATIONS")

  (setq count 0)

  (setq rec
    (tblnext "APPID" T)
  )

  (while rec

    (setq name
      (cdr (assoc 2 rec))
    )

    (if name

      (progn

        (setq count
          (1+ count)
        )

        (princ
          (strcat
            "\n"
            name
          )
        )

      )

    )

    (setq rec
      (tblnext "APPID")
    )

  )

  (princ
    (strcat
      "\nTotal registered applications: "
      (itoa count)
    )
  )
)


;; =====================================================================
;; Main Command
;; =====================================================================

(defun C:CHECKREVIT
  (/ hasApp analysis totalEntities revitEntities result)

  (vl-load-com)

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n               REVIT DWG EXPORT CHECK")
  (princ "\n============================================================")

  (princ
    (strcat
      "\nDrawing: "
      (getvar "DWGNAME")
    )
  )

  (princ
    (strcat
      "\nPath: "
      (getvar "DWGPREFIX")
    )
  )


  ;; =================================================================
  ;; APPID TEST
  ;; =================================================================

  (CR:PrintHeader "REVIT REGISTERED APPLICATION")

  (setq hasApp
    (CR:HasRevitAppID)
  )

  (if hasApp

    (princ
      "\nREVIT registered application: YES"
    )

    (princ
      "\nREVIT registered application: NO"
    )

  )


  ;; =================================================================
  ;; List all APPIDs
  ;; =================================================================

  (CR:ListRegApps)


  ;; =================================================================
  ;; XDATA TEST
  ;; =================================================================

  (setq analysis
    (CR:AnalyzeRevitXData)
  )

  (setq totalEntities
    (nth 0 analysis)
  )

  (setq revitEntities
    (nth 1 analysis)
  )


  ;; =================================================================
  ;; Determine result
  ;; =================================================================

  (cond

    ;; -------------------------------------------------------------
    ;; APPID + actual REVIT XData
    ;; -------------------------------------------------------------

    ((and
       hasApp
       (> revitEntities 0)
     )

     (setq result
       "STRONG EVIDENCE OF REVIT EXPORT"
     )
    )


    ;; -------------------------------------------------------------
    ;; APPID exists but no entities currently have REVIT XData
    ;; -------------------------------------------------------------

    ((and
       hasApp
       (= revitEntities 0)
     )

     (setq result
       "POSSIBLE REVIT ASSOCIATION"
     )
    )


    ;; -------------------------------------------------------------
    ;; Unusual case:
    ;; XData found but APPID lookup failed
    ;; -------------------------------------------------------------

    ((> revitEntities 0)

     (setq result
       "REVIT XDATA DETECTED"
     )
    )


    ;; -------------------------------------------------------------
    ;; Neither marker exists
    ;; -------------------------------------------------------------

    (T

     (setq result
       "NO REVIT EXPORT EVIDENCE DETECTED"
     )
    )

  )


  ;; =================================================================
  ;; FINAL RESULT
  ;; =================================================================

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                       RESULT")
  (princ "\n============================================================")

  (princ
    (strcat
      "\nREVIT APPID: "
      (if hasApp "YES" "NO")
    )
  )

  (princ
    (strcat
      "\nREVIT XData entities: "
      (itoa revitEntities)
    )
  )

  (princ
    (strcat
      "\nTotal entities scanned: "
      (itoa totalEntities)
    )
  )

  (princ
    (strcat
      "\nREVIT XData percentage: "
      (CR:Percent revitEntities totalEntities)
      "%"
    )
  )

  (princ "\n")
  (princ
    (strcat
      "\nRESULT: "
      result
    )
  )


  ;; =================================================================
  ;; Interpretation
  ;; =================================================================

  (princ "\n")
  (princ "\n------------------------------------------------------------")
  (princ "\nINTERPRETATION")
  (princ "\n------------------------------------------------------------")

  (cond

    ((and hasApp (> revitEntities 0))

      (princ
        "\nThe REVIT registered application exists and actual drawing"
      )

      (princ
        "\nentities contain XData registered to REVIT."
      )

      (princ
        "\n"
      )

      (princ
        "\nThis is strong evidence that the DWG originated from or was"
      )

      (princ
        "\nprocessed through a Revit DWG export workflow."
      )

    )


    ((and hasApp (= revitEntities 0))

      (princ
        "\nThe REVIT registered application exists, but no graphical"
      )

      (princ
        "\nentities currently contain REVIT XData."
      )

      (princ
        "\n"
      )

      (princ
        "\nThis may indicate previous Revit content that was deleted,"
      )

      (princ
        "\npurged, copied, or otherwise modified."
      )

    )


    ((> revitEntities 0)

      (princ
        "\nEntities containing REVIT XData were detected."
      )

      (princ
        "\n"
      )

      (princ
        "\nThis is strong Revit-related evidence even though the APPID"
      )

      (princ
        "\nlookup did not return REVIT."
      )

    )


    (T

      (princ
        "\nNeither a REVIT registered application nor REVIT entity"
      )

      (princ
        "\nXData was detected."
      )

      (princ
        "\n"
      )

      (princ
        "\nThis means no explicit Revit export fingerprint was found."
      )

    )

  )


  ;; =================================================================
  ;; Warning
  ;; =================================================================

  (princ "\n")
  (princ "\n------------------------------------------------------------")
  (princ "\nIMPORTANT")
  (princ "\n------------------------------------------------------------")

  (princ
    "\nThis test detects known Revit DWG fingerprints."
  )

  (princ
    "\n"
  )

  (princ
    "\nA negative result does NOT prove that the DWG was never"
  )

  (princ
    "\nexported from Revit. Revit XData may have been removed by"
  )

  (princ
    "\npurging, copying geometry into another DWG, conversion,"
  )

  (princ
    "\nthird-party processing, or other cleanup operations."
  )


  ;; =================================================================
  ;; Footer
  ;; =================================================================

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                 CHECK COMPLETE")
  (princ "\n============================================================")
  (princ "\n")

  (princ)
)


;; =====================================================================
;; Load Message
;; =====================================================================

(princ "\nCheckRevitExport.lsp loaded.")
(princ "\nRun CHECKREVIT to inspect the current DWG.")
(princ)
