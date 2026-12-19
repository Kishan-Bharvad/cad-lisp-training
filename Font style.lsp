(load "C:/Program Files (x86)/system136/CheckServerAndRun.lsp")

(defun string-split (str sep / pos start result)
  (setq start 0
        result '())
  (while (setq pos (vl-string-search sep str start))
    (setq result (cons (substr str (1+ start) (- pos start)) result))
    (setq start (+ pos (strlen sep))))
  (setq result (cons (substr str (1+ start)) result)) ; Add the last part
  (reverse result)
)

(defun string-title-case (str)
  ;; Convert text to title case, considering the first letter of each word.
  (setq result '())
  ;; Split the string into words by spaces
  (setq words (string-split str " "))
  ;; Process each word in the sentence
  (foreach word words
    (setq word (vl-string-left-trim " " (vl-string-right-trim " " word))) ; Trim spaces
    (if (> (strlen word) 0) ; Check if the word is not empty
      (setq word (strcat (substr word 1 1) (strcase (substr word 2) T))) ; Capitalize first letter, lower the rest
    )
    (setq result (cons word result))
  )
  ;; Reassemble words into a sentence and return the result
  (apply 'strcat (mapcar '(lambda (s) (strcat s " ")) (reverse result)))
)


(defun preserve-formatting-title-case (txt / parts current-text in-color-code ch)
  ;; Preserve formatting while applying title case.
  (setq parts '())
  (setq current-text "")
  (setq in-color-code nil) ; Flag to track if inside color code  
  ;; Iterate through the text character by character to preserve formatting
  (foreach ch (vl-string->list txt)
    (cond
      ;; Check for backslash formatting sequences (e.g., \C, \P, \W, \w, etc.)
      ((= ch 92) ; Check for backslash
       (if (> (strlen current-text) 0)
         (setq parts (cons (if in-color-code current-text (string-title-case current-text)) parts))) ; Save text part with title case, if not in color code
       (setq current-text "\\") ; Start a new formatting code
      )      
      ;; Detect the end of a formatting code (semicolon or other)
      ((or (= ch 59) (= ch 10)) ; Semicolon or newline indicates the end of a formatting code
       (setq current-text (strcat current-text (chr ch))) ; Add the semicolon/newline to close the formatting code
       (setq parts (cons current-text parts)) ; Save the full formatting code
       (setq current-text "") ; Reset current text
       (setq in-color-code nil) ; Exit color code
      )      
      ;; Handle special case for \W and \w
      ((= (substr current-text 1 2) "\\W") ; Upper case code
       (setq current-text (strcat current-text (chr ch)))
      )
      ((= (substr current-text 1 2) "\\w") ; Lower case code
       (setq current-text (strcat current-text (chr ch)))
      )
      ;; For normal characters, append to the current text string
      (t
       (setq current-text (strcat current-text (chr ch))) ; Add character to current text
      )
    )
  )
  
  ;; Save any remaining text after processing all characters
  (if (> (strlen current-text) 0)
    (setq parts (cons (if in-color-code current-text (string-title-case current-text)) parts))) ; Save the last part
  
  ;; Reassemble the parts
  (apply 'strcat (reverse parts))
)


(defun SetTextPropsAndConvert (/ ss i ent obj textStyleObj acadDoc textStyles newStyle mtext-string start end userHeight layerName)
  ;; Get the active document and the TextStyles collection
  (setq acadDoc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq textStyles (vla-get-TextStyles acadDoc))

  ;; Check if the "Roman" style exists, create it if it doesn't
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Item (list textStyles "Roman"))))
    (setq textStyleObj (vla-Item textStyles "Roman"))
    ;; If it doesn't exist, create a new text style with "Roman" font
    (progn
      (setq newStyle (vla-Add textStyles "Roman"))
      (vla-put-FontFile newStyle "Roman")
      (setq textStyleObj newStyle)
    )
  )

  ;; Ask the user for the desired text height
  (setq userHeight (getreal "\nEnter the desired text height: "))
  (if (not userHeight)
    (setq userHeight 100))  ;; Set default height if user cancels

  ;; Select all TEXT and MTEXT objects in the drawing
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))

  ;; Loop through each entity in the selection set
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))                     ;; Get entity name
        (setq obj (vlax-ename->vla-object ent))      ;; Convert to ActiveX object

        ;; Get the layer name of the object
        (setq layerName (vla-get-Layer obj))

        ;; Check if the layer name matches the pattern "_AEON" (case-insensitive)
        (if (wcmatch layerName "_[Aa][Ee][Oo][N]*")
          (progn
            ;; Set color to black and white (Index color 7)
            (vla-put-Color obj 7)

            ;; Set text height if the property is available (applies to both TEXT and MTEXT)
            (if (or (vlax-property-available-p obj 'Height)
                    (vlax-property-available-p obj 'TextHeight))
              (vla-put-Height obj userHeight))

            ;; Set the text style to "Roman" if available (applies to both TEXT and MTEXT)
            (if (or (vlax-property-available-p obj 'StyleName)
                    (vlax-property-available-p obj 'TextStyle))
              (if (vlax-property-available-p obj 'StyleName)
                (vla-put-StyleName obj "Roman")
                (vla-put-TextStyle obj textStyleObj))
            )

            ;; Handle MTEXT and TEXT separately for title case and color
            (cond
              ;; For MTEXT entities
              ((eq (vla-get-ObjectName obj) "AcDbMText")
                ;; Get the MText string
                (setq mtext-string (vla-get-TextString obj))

                ;; Replace existing \C color codes with new color
                (setq start (vl-string-search "\\C" mtext-string))
                (while start
                  (setq end (vl-string-search ";" mtext-string (1+ start)))
                  (if (and start end (> end start))
                    (setq mtext-string (strcat (substr mtext-string 1 start) "\\C7" (substr mtext-string (+ end 1)))))
                  (setq start (vl-string-search "\\C" mtext-string (1+ end)))
                )

                ;; Convert MTEXT to title case
                (setq mtextList (string-split mtext-string "\\P")) ; Split by paragraph
                (setq mtextList (mapcar 'preserve-formatting-title-case mtextList)) ; Apply title case
                (setq new-mtext-string (apply 'strcat (mapcar '(lambda (s) (strcat s "\\P")) mtextList))) ; Reassemble
                (vla-put-TextString obj new-mtext-string) ; Set the new MTEXT content
              )
              
              ;; For TEXT entities
              (t
                ;; Convert the text to title case
                (setq txt (vla-get-TextString obj))
                (vla-put-TextString obj (string-title-case txt))
              )
            )
          ) ;; End if layer matches pattern
        ) ;; End layer check
        ;; Increment the counter
        (setq i (1+ i))
      ) ;; End while
      (princ "\nText properties updated and converted to title case.")
    ) ;; End progn
  ) ;; End if
  (princ) ;; Exit quietly
)


(defun c:CHANGETEXTPROPS()
  (if (c:CheckServer)
    (progn
      (SetTextPropsAndConvert)
      (princ)
    )
    (princ "\nServer name did not match. Execution halted.")
  )
)















; (defun preserve-formatting-title-case (txt)
;   (setq parts '())
;   (setq current-text "")
;   (setq in-color-code nil) ; Flag to track if inside color code
  
;   ;; Iterate through the text character by character to preserve formatting
;   (foreach ch (vl-string->list txt)
;     (cond
;       ;; Check for backslash formatting sequences (e.g., \C, \P, \L, etc.)
;       ((= ch 92) ; Check for backslash
;        (if (> (strlen current-text) 0)
;          (setq parts (cons (if in-color-code current-text (string-title-case current-text)) parts))) ; Save text part with title case, if not in color code
;        (setq current-text "\\") ; Start a new formatting code
;       )
      
;       ;; Detect color code start (\C), track the next numbers as part of the code
;       ((and (not in-color-code) (= (substr current-text 1 2) "\\C"))
;        (setq in-color-code t)
;        (setq current-text (strcat current-text (chr ch))) ; Keep adding to the color code
;       )
      
;       ;; End of color code (detect the semicolon after \Cxxx;)
;       ((and in-color-code (= ch 59)) ; End of color code (semicolon)
;        (setq current-text (strcat current-text (chr ch))) ; Add the semicolon to close the color code
;        (setq parts (cons current-text parts)) ; Save the full color code
;        (setq current-text "") ; Reset current text
;        (setq in-color-code nil) ; Exit color code
;       )

;       ;; For normal characters, append to the current text string
;       (t
;        (setq current-text (strcat current-text (chr ch))) ; Add character to current text
;       )
;     )
;   )
  
;   ;; Save any remaining text after processing all characters
;   (if (> (strlen current-text) 0)
;     (setq parts (cons (if in-color-code current-text (string-title-case current-text)) parts))) ; Save the last part
  
;   ;; Reassemble the parts
;   (apply 'strcat (reverse parts))
; )