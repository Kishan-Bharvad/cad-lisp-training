(load "C:/Program Files (x86)/system136/CheckServerAndRun.lsp")

(defun block-name-with-leader()
  (setq acad (vlax-get-acad-object))
  (setq doc (vla-get-ActiveDocument acad))
  (setq processed-block-names '())                      ; List of processed block names
  (setq processed-text-boxes '())                       ; List of text bounding boxes to track positions
  (setq i 0)                                            ; Counter for loop
  (setq ht (getreal "\nEnter the desired distance from the block: "))
  ; Select all block references in the drawing
  (setq ss (ssget "X" '((0 . "INSERT"))))  
  ; Check if the selection set is not empty
  (if ss
    (progn
      ; Use a while loop instead of a repeat loop
      (while (< i (sslength ss))
        (setq block (ssname ss i))                                 ; Get block entity
        (setq block-obj (vlax-ename->vla-object block))            ; Convert entity to VLA object
        (setq block-name (vla-get-Name block-obj))                 ; Extract block name
        (setq block-position (vlax-get block-obj 'InsertionPoint)) ; Get block insertion point
        (setq layer-name (vla-get-Layer block-obj))                ; Get block layer name
        
        ; Check if block name has been processed and layer contains "_AEON" or "_aeon"
        (if (and (not (member block-name processed-block-names)) 
                 (or (wcmatch layer-name "*_AEON*") (wcmatch layer-name "*_aeon*")))
          (progn
            ; Initial text position (offset by 500 units)
            (setq text-position (list (+ (car block-position) ht)
                                      (+ (cadr block-position) ht)
                                      (caddr block-position)))
            
            ; Measure text bounding box (rough size of the text)
            (setq text-height 2.5)  ; Example text height, adjust as needed
            (setq text-length (* (strlen block-name) text-height 0.6)) ; Approximate length based on name length
                      
            ; Define the bounding box for the current text (for overlap checking)
            (setq text-bbox (list (list (car text-position) (cadr text-position)) ; Lower-left corner
                                  (list (+ (car text-position) text-length)      ; Upper-right corner
                                        (+ (cadr text-position) text-height))))
            
            ; Check if the new text position overlaps with any previous text
            (foreach bbox processed-text-boxes
              (while (or (and (>= (car (car bbox)) (car (car text-bbox))) ; Overlap in X-axis
                              (<= (car (car bbox)) (car (cadr text-bbox))))
                         (and (>= (cadr (car bbox)) (cadr (car text-bbox))) ; Overlap in Y-axis
                              (<= (cadr (car bbox)) (cadr (cadr text-bbox)))))
                ; Adjust position if overlap is detected (move text further away)
                (setq text-position (list (+ (car text-position) 100) ; Shift X by 100 units
                                          (+ (cadr text-position) 100)
                                          (caddr text-position)))
                ; Recalculate bounding box after adjustment
                (setq text-bbox (list (list (car text-position) (cadr text-position))
                                      (list (+ (car text-position) text-length)
                                            (+ (cadr text-position) text-height))))
              )
            )

            ; Create an MLeader with the block name at the new position
            (command "_.LEADER" block-position text-position "" block-name "")
            
            ; Regenerate document to reflect changes
            (vla-Regen doc acActiveViewport)
            
            ; Add current block name to processed list
            (setq processed-block-names (cons block-name processed-block-names))
            ; Add current text bounding box to the list for future overlap checks
            (setq processed-text-boxes (cons text-bbox processed-text-boxes))
            
          )
        )
        
        ; Increment the counter
        (setq i (1+ i))
      )
    )
    (princ "\nNo blocks found in the drawing.")
  )
  
  (princ "\nFinished processing all blocks.")
  (princ)
)


;; Command definition to call the function
(defun c:AEONBLOCKNAME()
  (if (c:CheckServer)
    (progn
      (block-name-with-leader)
      (princ)
    )
    (princ "\nServer name did not match. Execution halted.")
  )
)