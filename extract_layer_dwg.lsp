(defun c:EXTRACTLAYERDWG (/ layerRecord layerName selectionSet outputFile
                          outputPrefix extractedCount skippedCount)
  (setq outputPrefix (getvar "DWGPREFIX")
        extractedCount 0
        skippedCount 0
        layerRecord (tblnext "LAYER" T))

  (while layerRecord
    (setq layerName (cdr (assoc 2 layerRecord)))

    (if (setq selectionSet
              (ssget "_X" (list (cons 8 layerName))))
      (progn
        (setq outputFile (strcat outputPrefix layerName ".dwg"))
        (command "_.-WBLOCK" outputFile "" "0,0,0" selectionSet "")
        (setq extractedCount (1+ extractedCount))
        (princ (strcat "\nExtracted " layerName " to: " outputFile)))
      (setq skippedCount (1+ skippedCount)))

    (setq layerRecord (tblnext "LAYER")))

  (princ
    (strcat "\nExtracted " (itoa extractedCount)
            " layer DWG(s); skipped " (itoa skippedCount)
            " empty layer(s)."))
  (princ)
)
