;; =====================================================================
;; RemoveRevitData.lsp
;;
;; Command:
;;     REMOVEREVITDATA
;;
;; Purpose:
;;     Removes REVIT XData from graphical entities in the current DWG.
;;     After the XData is removed, attempts to purge the unused REVIT
;;     registered application.
;;
;; IMPORTANT:
;;     - Does NOT delete drawing geometry.
;;     - Does NOT modify layers or block definitions.
;;     - Does NOT remove XData belonging to other applications.
;;     - Only targets XData registered under application name "REVIT".
;;
;; Recommended:
;;     Save a backup before running.
;; =====================================================================

(vl-load-com)


;; =====================================================================
;; Utility: Print section header
;; =====================================================================

(defun RR:PrintHeader (text)

  (princ "\n")
  (princ "\n------------------------------------------------------------")
  (princ (strcat "\n" text))
  (princ "\n------------------------------------------------------------")

)


;; =====================================================================
;; Check whether REVIT exists in APPID table
;; =====================================================================

(defun RR:HasRevitAppID ()

  (if (tblsearch "APPID" "REVIT")
    T
    nil
  )

)


;; =====================================================================
;; Determine whether entity contains REVIT XData
;; =====================================================================

(defun RR:GetRevitXData (ent / data item found)

  ;; Request only REVIT XData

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
;; Count entities containing REVIT XData
;; =====================================================================

(defun RR:CountRevitEntities
  (/ ss i ent count)

  (setq count 0)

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

        (if (RR:GetRevitXData ent)

          (setq count
            (1+ count)
          )

        )

        (setq i
          (1+ i)
        )

      )

    )

  )

  count

)


;; =====================================================================
;; Remove REVIT XData from one entity
;;
;; AutoCAD allows application-specific XData removal by supplying
;; a -3 group containing only the application name.
;;
;; Example:
;;
;;     (-3 ("REVIT"))
;;
;; =====================================================================

(defun RR:RemoveRevitXDataFromEntity (ent / result)

  (setq result
    (vl-catch-all-apply
      'entmod
      (list
        (list
          (cons -1 ent)
          (list -3 (list "REVIT"))
        )
      )
    )
  )

  (if (vl-catch-all-error-p result)
    nil
    T
  )

)


;; =====================================================================
;; Remove REVIT XData from all graphical entities
;; =====================================================================

(defun RR:RemoveAllRevitXData
  (/ ss i ent found removed failed)

  (setq found   0)
  (setq removed 0)
  (setq failed  0)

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

        ;; Only modify entities that actually have REVIT XData.

        (if (RR:GetRevitXData ent)

          (progn

            (setq found
              (1+ found)
            )

            (if (RR:RemoveRevitXDataFromEntity ent)

              (setq removed
                (1+ removed)
              )

              (setq failed
                (1+ failed)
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

  ;; Regenerate after modifications.

  (command "_.REGEN")

  ;; Return statistics.

  (list
    found
    removed
    failed
  )

)


;; =====================================================================
;; Main Command
;; =====================================================================

(defun C:REMOVEREVITDATA
  (/ hasApp countBefore answer
     stats found removed failed
     countAfter)

  (vl-load-com)

  ;; -------------------------------------------------------------
  ;; Header
  ;; -------------------------------------------------------------

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n              REMOVE REVIT DWG DATA")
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


  ;; -------------------------------------------------------------
  ;; Initial scan
  ;; -------------------------------------------------------------

  (RR:PrintHeader "INITIAL SCAN")

  (setq hasApp
    (RR:HasRevitAppID)
  )

  (setq countBefore
    (RR:CountRevitEntities)
  )

  (princ
    (strcat
      "\nREVIT registered application: "
      (if hasApp "YES" "NO")
    )
  )

  (princ
    (strcat
      "\nEntities containing REVIT XData: "
      (itoa countBefore)
    )
  )


  ;; -------------------------------------------------------------
  ;; Nothing to remove
  ;; -------------------------------------------------------------

  (if (= countBefore 0)

    (progn

      (princ "\n")

      (if hasApp

        (progn

          (princ
            "\nNo graphical entities containing REVIT XData were found."
          )

          (princ
            "\nThe REVIT RegApp may already be unreferenced."
          )

          (princ
            "\nYou can purge it using:"
          )

          (princ
            "\n"
          )

          (princ
            "\n  -PURGE"
          )

          (princ
            "\n  Regapps"
          )

          (princ
            "\n  REVIT"
          )

          (princ
            "\n  No"
          )

        )

        (princ
          "\nNo REVIT XData or REVIT registered application was found."
        )

      )

    )


    ;; -------------------------------------------------------------
    ;; REVIT XData was found
    ;; -------------------------------------------------------------

    (progn

      (RR:PrintHeader "CONFIRMATION")

      (princ
        (strcat
          "\nThis will remove REVIT XData from "
          (itoa countBefore)
          " entities."
        )
      )

      (princ
        "\nOther application XData will not be intentionally removed."
      )

      (princ "\n")

      (initget "Yes No")

      (setq answer
        (getkword
          "\nRemove REVIT XData? [Yes/No] <No>: "
        )
      )

      ;; Treat Enter as No.

      (if (= answer "Yes")

        (progn

          ;; -------------------------------------------------------
          ;; Remove XData
          ;; -------------------------------------------------------

          (RR:PrintHeader "REMOVING REVIT XDATA")

          (setq stats
            (RR:RemoveAllRevitXData)
          )

          (setq found
            (nth 0 stats)
          )

          (setq removed
            (nth 1 stats)
          )

          (setq failed
            (nth 2 stats)
          )


          ;; -------------------------------------------------------
          ;; Verify removal
          ;; -------------------------------------------------------

          (setq countAfter
            (RR:CountRevitEntities)
          )

          (princ
            (strcat
              "\nEntities found: "
              (itoa found)
            )
          )

          (princ
            (strcat
              "\nEntities modified: "
              (itoa removed)
            )
          )

          (princ
            (strcat
              "\nModification failures: "
              (itoa failed)
            )
          )

          (princ
            (strcat
              "\nEntities still containing REVIT XData: "
              (itoa countAfter)
            )
          )


          ;; -------------------------------------------------------
          ;; Purge RegApp
          ;; -------------------------------------------------------

          (if (= countAfter 0)

            (progn

              (RR:PrintHeader "PURGING REVIT REGAPP")

              (princ
                "\nAll detected REVIT entity XData has been removed."
              )

              (princ
                "\nAttempting to purge the REVIT registered application..."
              )

              ;; Use native AutoCAD purge mechanism.
              ;;
              ;; RegApps can only be purged after nothing references them.

              (command
                "_.-PURGE"
                "_Regapps"
                "REVIT"
                "_No"
              )

            )

            (progn

              (RR:PrintHeader "REGAPP NOT PURGED")

              (princ
                "\nREVIT XData still exists on one or more entities."
              )

              (princ
                "\nThe REVIT RegApp will not be intentionally purged."
              )

            )

          )


          ;; -------------------------------------------------------
          ;; Final verification
          ;; -------------------------------------------------------

          (RR:PrintHeader "FINAL VERIFICATION")

          (setq countAfter
            (RR:CountRevitEntities)
          )

          (setq hasApp
            (RR:HasRevitAppID)
          )

          (princ
            (strcat
              "\nREVIT registered application: "
              (if hasApp "YES" "NO")
            )
          )

          (princ
            (strcat
              "\nEntities containing REVIT XData: "
              (itoa countAfter)
            )
          )


          ;; -------------------------------------------------------
          ;; Result
          ;; -------------------------------------------------------

          (princ "\n")
          (princ "\n============================================================")
          (princ "\n                       RESULT")
          (princ "\n============================================================")

          (cond

            ;; Everything removed.

            ((and
               (not hasApp)
               (= countAfter 0)
             )

             (princ
               "\nREVIT XData removed successfully."
             )

             (princ
               "\nREVIT registered application purged successfully."
             )

             (princ
               "\n"
             )

             (princ
               "\nRESULT: REVIT DATA REMOVED"
             )

            )


            ;; XData gone, APPID still exists.

            ((and
               hasApp
               (= countAfter 0)
             )

             (princ
               "\nREVIT XData was removed successfully."
             )

             (princ
               "\nThe REVIT registered application still exists."
             )

             (princ
               "\n"
             )

             (princ
               "\nRESULT: XDATA REMOVED; REGAPP STILL PRESENT"
             )

            )


            ;; Something still references REVIT.

            (T

             (princ
               "\nOne or more entities still contain REVIT XData."
             )

             (princ
               "\n"
             )

             (princ
               "\nRESULT: PARTIAL REMOVAL"
             )

            )

          )


          ;; -------------------------------------------------------
          ;; Reminder
          ;; -------------------------------------------------------

          (princ "\n")
          (princ "\nSave the DWG to persist these changes.")

        )


        ;; ---------------------------------------------------------
        ;; User selected No
        ;; ---------------------------------------------------------

        (progn

          (princ "\n")
          (princ "\nOperation cancelled.")
          (princ "\nNo changes were made.")

        )

      )

    )

  )


  ;; -------------------------------------------------------------
  ;; Footer
  ;; -------------------------------------------------------------

  (princ "\n")
  (princ "\n============================================================")
  (princ "\n                    COMMAND COMPLETE")
  (princ "\n============================================================")
  (princ "\n")

  (princ)

)


;; =====================================================================
;; Load Message
;; =====================================================================

(princ "\nRemoveRevitData.lsp loaded.")
(princ "\nRun REMOVEREVITDATA to remove REVIT XData.")
(princ)