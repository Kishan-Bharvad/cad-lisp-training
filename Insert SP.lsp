(load "C:/Program Files (x86)/system136/CheckServerAndRun.lsp")


(setvar 'cmdecho 0)
(vl-load-com)

(defun SS (blkname / *error* ssia doc svnames svvals v1 rectss n ucschanged v3)  
  ;; Error handling function
  (defun *error* (errmsg)
    (if (not (wcmatch errmsg "Function cancelled,quit / exit abort,console break"))
      (princ (strcat "\nError: " errmsg))
    )
    (if ucschanged (command-s "_.ucs" "_previous"))
    (mapcar 'setvar svnames svvals) ;; reset System Variables
    (vla-endundomark doc)
    (princ)
  )
  ;; Function to insert sprinklers and manage manual placement
  (defun ssia (/ delta LL nLong longEdge longSpacing nShort shortEdge shortSpacing spcX spcY)
    (setq delta (reverse (cdr (reverse (mapcar 'abs (mapcar '- v3 v1)))))
      LL (mapcar 'min v1 v3)
      longEdge (apply 'max delta)
      shortEdge (apply 'min delta)
      longSpacing userLongSpacing
      shortSpacing userShortSpacing
    )
    ;; Check orientation (Horizontal or Vertical)
    (if (> (abs (- (car v1) (car v3))) (abs (- (cadr v1) (cadr v3))))
      ;; Horizontal orientation
      (setq nLong (+ (fix (/ longEdge longSpacing)) (if (= (rem longEdge longSpacing) 0) 0 1))
            nShort (+ (fix (/ shortEdge shortSpacing)) (if (= (rem shortEdge shortSpacing) 0) 0 1))
            spcX longSpacing spcY shortSpacing)
      ;; Vertical orientation
      (setq nLong (+ (fix (/ shortEdge shortSpacing)) (if (= (rem shortEdge shortSpacing) 0) 0 1))
            nShort (+ (fix (/ longEdge longSpacing)) (if (= (rem longEdge longSpacing) 0) 0 1))
            spcX shortSpacing spcY longSpacing)
    )
    ;; Initial placement of sprinklers
    (setq x1 (car LL))
    (setq y1 (cadr LL))
    (setq x (+ x1 (/ spcX 2)))
    (setq y (+ y1 (/ spcY 2)))
    (setq p (list x y 0.0))
    ;; Loop to insert blocks at calculated positions
    (setq i 0 j 0)
    (while (< j nShort)
      (setq x (car p))
      (setq i 0)
      (while (< i nLong)
        (command "_.insert" blkname (list x y 0.0) 1.0 1.0 0.0) ;; Inserting the block
        (setq x (+ x spcX))
        (setq i (1+ i))
      )
      (setq y (+ y spcY))
      (setq j (1+ j))
    )
  )
  ;; Start of main function
  (vla-startundomark (setq doc (vla-get-activedocument (vlax-get-acad-object))))
  (setq svnames '(cmdecho ucsfollow osmode blipmode)
        svvals (mapcar 'getvar svnames))
  (mapcar 'setvar svnames '(0 0)) ;; Disable system variables
  ;; Get spacing inputs
  (initget 1)
  (setq userLongSpacing (getdist "\nEnter desired spacing between block in the long direction: "))
  (setq userShortSpacing (getdist "\nEnter desired spacing between block in the short direction: "))
  ;; Select the area or polyline
  (setq v1 (getpoint "\nFirst Corner of rectangular area for Sprinklers, or [Select]: "))
  ;; Handle polyline selection or manual point selection
  (if (= v1 "Select")
    (progn
      (prompt "\nSelect rectangular polylines.")
      (if (setq rectss (ssget '((0 . "LWPOLYLINE") (90 . 4) (-4 . "&") (70 . 1))))
        (progn
          (mapcar 'setvar svnames '(0 0 0 0)) ;; Disable other settings
          (repeat (setq n (sslength rectss))
            (setq rect (ssname rectss (setq n (1- n))))
            (command "_.ucs" "_object" rect)
            (setq ucschanged T)
            (setq v1 (trans (vlax-curve-getPointAtParam rect 0) 0 1)
                  v3 (trans (vlax-curve-getPointAtParam rect 2) 0 1))
            (ssia) ;; Call the sprinkler placement subroutine
            (command "_.ucs" "_previous")
            (setq ucschanged nil)
          )
        )
        (prompt "\nNo closed 4-vertex Polyline(s) selected.")
      )
    )
    (progn
      (setq v3 (getcorner v1 "\nOpposite Corner: "))
      (mapcar 'setvar svnames '(0 0 0 0 0)) ;; Disable system variables
      (ssia) ;; Call the sprinkler placement subroutine
    )
  )
  ;; Reset system variables and end undo mark
  (mapcar 'setvar svnames svvals)
  (vla-endundomark doc)
  (princ)
)


(defun c:SSP()
  ;; First check if the server name is "L-11"
  
    (progn
      ;; Proceed with selecting the block and running SS if the server name is "L-11"
      (setq blk (car (entsel "\nSelect a block reference: ")))
      (setq blkName (cdr (assoc 2 (entget blk))))
      (SS blkName)
    )
    (prompt "\nOperation aborted due to server name mismatch.")
  )

(princ)