(load "C:/Program Files (x86)/system136/CheckServerAndRun.lsp")

(defun rgb-to-int (r g b)
  "Convert RGB values to a single integer for true color."
  (+ (lsh r 16) (lsh g 8) b)
)

(defun c:AEONGREYSCALE (/ ss i ent obj mtext-string start end new-color-code new-mtext-string dxfData modifiedDXFData acbylayer grayColor)
  ;; Check server first
  (if (c:CheckServer)
    (progn
  (setq colorGray 8) ; Gray color code
  (setq colorByBlock 0) ; ByBlock color code
  (setq acbylayer 256) ; ByLayer constant  
  (setq layerList (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object)))) ; Get all layers
  (setq layerCount (vla-get-Count layerList)) ; Get the number of layers
  (setq layerIndex 0)  
  (while (< layerIndex layerCount)
    (setq layer (vla-item layerList layerIndex)) ; Get each layer
    (setq layerName (vla-get-Name layer)) ; Get the name of the layer    
    ;; Skip layers that start with "_AEON"
    (if (not (wcmatch layerName "_AEON*"))
      (progn
        ;; Change the layer color to gray
        (vla-put-Color layer colorGray)        
        ;; Select all entities on the current layer
        (setq ss (ssget "X" (list (cons 8 layerName))))
        
        (if ss
          (progn
            (setq totalEnts (sslength ss)) ; Get the total number of selected entities
            (setq i 0)
            
            (while (< i totalEnts)
              (setq ent (ssname ss i)) ; Get the entity name
              (setq dxfData (entget ent))
              
              ;; Check for MText objects and update the color codes inside MText strings
              (if (= (cdr (assoc 0 dxfData)) "MTEXT")
                (progn
                  ;; Get the MText string
                  (setq mtext-string (cdr (assoc 1 dxfData)))
                  
                  ;; Find the position of \C and ;
                  (setq start (vl-string-search "\\C" mtext-string))
                  (if start
                    (progn
                      (setq end (vl-string-search ";" mtext-string (1+ start)))
                      ;; Proceed only if both `start` and `end` are valid
                      (if (and start end (> end start))
                        (progn
                          ;; Specify the new color code (e.g., 8 for gray)
                          (setq new-color-code "8")
                          
                          ;; Construct the new MText string with updated color code
                          (setq new-mtext-string
                            (strcat (substr mtext-string 1 start) "\\C" new-color-code (substr mtext-string (+ end 1)))
                          )
                          
                          ;; Update the MText entity with the new string
                          (entmod (subst (cons 1 new-mtext-string) (assoc 1 dxfData) dxfData))
                          (entupd ent)
                        )
                        (princ "\nNo valid color code found in MText string.")
                      )
                    )
                  )
                )                
                ;; For other entities, change the color if necessary
                (progn
                  ;; If ByBlock or TrueColor present, change to grayscale
                  (setq modifiedDXFData
                    (cond
                      ((assoc 420 dxfData) ; TrueColor present
                       ;; Ensure only 420 (TrueColor) is modified, avoid modifying other binary data
                       (subst (cons 420 (rgb-to-int 128 128 128)) (assoc 420 dxfData) dxfData))
                      ((assoc 62 dxfData) ; Standard color
                       (subst (cons 62 colorGray) (assoc 62 dxfData) dxfData))
                    )
                  )                  
                  ;; Apply the modified DXF data to the entity
                  (entmod modifiedDXFData)
                )
              )              
              ;; Move to the next entity
              (setq i (1+ i))
            )
          )
        )
      )
    )    
    (setq layerIndex (1+ layerIndex))
  )  
  ;; Set all dimensions to ByLayer
  (vlax-for block (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object)))
    (vlax-for obj block
      (if (wcmatch (vla-get-objectname obj) "AcDb*Dimension")
        (foreach prop '(Color DimensionLineColor ExtensionLineColor TextColor)
          (vl-catch-all-apply 'vlax-put-property (list obj prop acbylayer))
        )
        (vl-catch-all-apply 'vla-put-color (list obj acbylayer))
      )
    )
  )  
  (princ "All layers (except those starting with '_AEON') and their entities have been changed to gray.") ; Print message upon completion
  (princ)
  )
  (princ "\nServer name did not match. Execution halted.")
  )
)
