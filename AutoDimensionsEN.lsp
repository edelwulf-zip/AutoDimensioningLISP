  ;; WARNING! LISP WILL REFER TO "NASSDIM" UNLESS OTHER DIMSTYLE IS SPECIFIED
  ;; Code Author: Daniel A. Nass  - 05/20/2026

(defun c:DD ( / vpEnt vpObj nsel blkName blkEnt blkData 
                                  subEnt subData m1 m2 p1 p2 d1 offset count oldDimStyle 
                                  ang perpAng )
  (vl-load-com)
  
  ;; 0. Force all layers to be Visible and Thawed before processing
  (command "_.LAYON")
  (command "_.LAYTHW")
  
  ;; 1. Global Setup & System Variables
  (setvar "DIMASSOC" 2) ;; Ensure paper dimensions lock dynamically to the graphics
  
  ;; Save the user's current dimension style so we can restore it when finished
  (setq oldDimStyle (getvar "DIMSTYLE"))
  
  ;; Safety Check: Look inside the drawing database table definitions for "NASSDIM"
  (if (tblsearch "DIMSTYLE" "NASSDIM")
    (progn
      (command "_.DIMSTYLE" "_Restore" "NASSDIM")
      (princ "\nDimension Style set to \"NASSDIM\".")
    )
    (princ "\nWarning: \"NASSDIM\" style not found in this drawing! Using current style instead.")
  )

  ;; 2. Select the Viewport border frame
  (setq vpEnt (car (entsel "\nSelect Plant 3D Viewport boundary: ")))
  
  (if vpEnt
    (progn
      (setq vpObj (vlax-ename->vla-object vpEnt))
      (setq offset 12.0) ;; Distance the dimension floats off the line in Paper Space
      (setq count 0)
      
      ;; 3. Activate Model Space to access the nested graphic vectors
      (command "_.MSPACE")
      
      ;; 4. Select a component inside the viewport window
      (setq nsel (nentsel "\nSelect any Plant 3D component to fully dimension: "))
      
      (if (and nsel (caddr nsel))
        (progn
          ;; Get the entity name of the parent block structure containing the component graphics
          (setq blkEnt (car (last nsel))) 
          (setq blkData (entget blkEnt))
          
          ;; Extract the Block name definition to crawl its internal database structure
          (setq blkName (cdr (assoc 2 blkData)))
          
          ;; 5. Target the first sub-entity inside that block structure definition
          (setq subEnt (tblsearch "BLOCK" blkName))
          (setq subEnt (cdr (assoc -2 subEnt)))
          
          (princ "\nProcessing all internal primitive geometry vectors...")
          
          ;; 6. Loop through every single nested line inside this specific object block configuration
          (while subEnt
            (setq subData (entget subEnt))
            
            ;; Check if this piece of the component is a straight line vector segment
            (if (= (cdr (assoc 0 subData)) "LINE")
              (progn
                (setq m1 (cdr (assoc 10 subData))) ;; Vector Start Point (Model Space)
                (setq m2 (cdr (assoc 11 subData))) ;; Vector End Point (Model Space)
                
                ;; 7. Map coordinates: Model Space -> Viewport -> Paper Space
                (setq p1 (trans (trans m1 0 2) 2 3))
                (setq p2 (trans (trans m2 0 2) 2 3))
                
                ;; Bounce safely out to Paper Space layout to cleanly drop the graphics
                (command "_.PSPACE")
                
                ;; --- THE FIX: Calculate a dynamic perpendicular offset ---
                ;; Find the 2D angle of the line in Paper Space
                (setq ang (angle p1 p2))
                ;; Add 90 degrees (pi / 2 radians) to get the perpendicular direction
                (setq perpAng (+ ang (/ pi 2.0)))
                
                ;; Project a point 'offset' units away at that perpendicular angle
                (setq d1 (polar p1 perpAng offset))
                ;; ---------------------------------------------------------
                
                ;; Generate the flat aligned dimension using the active NASSDIM style
                (command "_.DIMALIGNED" p1 p2 d1)
                
                ;; Hop back into Model Space to keep reading the remaining internal block array
                (command "_.MSPACE")
                (setq count (1+ count))
              )
            )
            ;; Move to the next nested line segment piece inside the block container hierarchy
            (setq subEnt (entnext subEnt))
          )
          
          ;; Clean up workspace: switch back out to Paper Space layout sheet when done
          (command "_.PSPACE")
          (princ (strcat "\nSuccess! Automatically placed (" (itoa count) ") dimensions using NASSDIM."))
        )
        (progn
          (command "_.PSPACE")
          (princ "\nSelection was not part of a nested block arrangement.")
        )
      )
    )
    (princ "\nNo viewport boundary selected.")
  )
  
  ;; 8. Restore the user's original dimension style context
  (if (tblsearch "DIMSTYLE" oldDimStyle)
    (command "_.DIMSTYLE" "_Restore" oldDimStyle)
  )
  
  (princ)
)