  ;; WARNUNG! LISP WIRD AUF "NASSDIM" VERWIESEN, WENN KEIN ANDERER DIMSTYLE ANGEGEBEN IST.
  ;; Code-Ersteller: Daniel A. Nass - 20.05.2026

(defun c:DD ( / vpEnt vpObj nsel blkName blkEnt blkData 
                                  subEnt subData m1 m2 p1 p2 d1 offset count oldDimStyle 
                                  ang perpAng )
  (vl-load-com)
  
  ;; 0. Alle Layer einschalten und tauen vor der Verarbeitung
  (command "_.LAYON")
  (command "_.LAYTHW")
  
  ;; 1. Globales Setup & Systemvariablen
  (setvar "DIMASSOC" 2) ;; Sicherstellen, dass Papierbereichs-Bemaßungen dynamisch an der Grafik hängen
  
  ;; Aktuellen Bemaßungsstil des Benutzers speichern, um ihn am Ende wiederherzustellen
  (setq oldDimStyle (getvar "DIMSTYLE"))
  
  ;; Sicherheitsprüfung: Suchen in der Zeichnungsdatenbank nach dem Stil "NASSDIM"
  (if (tblsearch "DIMSTYLE" "NASSDIM")
    (progn
      (command "_.DIMSTYLE" "_Restore" "NASSDIM")
      (princ "\nBemassungsstil auf \"NASSDIM\" gesetzt.")
    )
    (princ "\nWarnung: Stil \"NASSDIM\" in dieser Zeichnung nicht gefunden! Verwende stattdessen den aktuellen Stil.")
  )

  ;; 2. Ansichtsfenster-Rahmen auswählen
  (setq vpEnt (car (entsel "\nPlant 3D Ansichtsfenster-Grenze auswaehlen: ")))
  
  (if vpEnt
    (progn
      (setq vpObj (vlax-ename->vla-object vpEnt))
      (setq offset 12.0) ;; Abstand, um den die Bemaßung im Papierbereich von der Linie absteht
      (setq count 0)
      
      ;; 3. Modellbereich aktivieren, um auf die verschachtelten Grafikvektoren zuzugreifen
      (command "_.MSPACE")
      
      ;; 4. Komponente innerhalb des Ansichtsfensters auswählen
      (setq nsel (nentsel "\nBeliebige Plant 3D Komponente fuer vollstaendige Bemassung auswaehlen: "))
      
      (if (and nsel (caddr nsel))
        (progn
          ;; Elementnamen des übergeordneten Blocks abrufen, der die Komponentengrafik enthält
          (setq blkEnt (car (last nsel))) 
          (setq blkData (entget blkEnt))
          
          ;; Blocknamen extrahieren, um dessen interne Datenbankstruktur zu durchlaufen
          (setq blkName (cdr (assoc 2 blkData)))
          
          ;; 5. Das erste Unterelement innerhalb dieser Blockdefinition ansteuern
          (setq subEnt (tblsearch "BLOCK" blkName))
          (setq subEnt (cdr (assoc -2 subEnt)))
          
          (princ "\nVerarbeite alle internen Geometrievektoren...")
          
          ;; 6. Schleife durch jede einzelne verschachtelte Linie innerhalb dieser spezifischen Blockkonfiguration
          (while subEnt
            (setq subData (entget subEnt))
            
            ;; Prüfen, ob dieser Teil der Komponente ein gerades Liniensegment ist
            (if (= (cdr (assoc 0 subData)) "LINE")
              (progn
                (setq m1 (cdr (assoc 10 subData))) ;; Vektor-Startpunkt (Modellbereich)
                (setq m2 (cdr (assoc 11 subData))) ;; Vektor-Endpunkt (Modellbereich)
                
                ;; 7. Koordinaten umrechnen: Modellbereich -> Ansichtsfenster -> Papierbereich
                (setq p1 (trans (trans m1 0 2) 2 3))
                (setq p2 (trans (trans m2 0 2) 2 3))
                
                ;; Sicher in den Papierbereich wechseln, um die Bemaßung sauber zu platzieren
                (command "_.PSPACE")
                
                ;; --- BERÄCHNUNG: Dynamischer rechtwinkliger Versatz ---
                ;; 2D-Winkel der Linie im Papierbereich ermitteln
                (setq ang (angle p1 p2))
                ;; 90 Grad (pi / 2 Radiant) addieren, um die rechtwinklige Richtung zu erhalten
                (setq perpAng (+ ang (/ pi 2.0)))
                
                ;; Einen Punkt im Abstand 'offset' in dieser rechtwinkligen Richtung projizieren
                (setq d1 (polar p1 perpAng offset))
                ;; ---------------------------------------------------------
                
                ;; Ausgerichtete Bemaßung mit dem aktiven NASSDIM-Stil erstellen
                (command "_.DIMALIGNED" p1 p2 d1)
                
                ;; Zurück in den Modellbereich wechseln, um die verbleibenden Elemente im Block zu lesen
                (command "_.MSPACE")
                (setq count (1+ count))
              )
            )
            ;; Zum nächsten verschachtelten Liniensegment in der Blockhierarchie wechseln
            (setq subEnt (entnext subEnt))
          )
          
          ;; Arbeitsbereich aufräumen: Am Ende zurück in das Papierbereich-Layout wechseln
          (command "_.PSPACE")
          (princ (strcat "\nErfolgreich! (" (itoa count) ") Bemassungen automatisch mit NASSDIM platziert."))
        )
        (progn
          (command "_.PSPACE")
          (princ "\nAuswahl war nicht Teil einer verschachtelten Blockanordnung.")
        )
      )
    )
    (princ "\nKeine Ansichtsfenster-Grenze ausgewaehlt.")
  )
  
  ;; 8. Den ursprünglichen Bemaßungsstil des Benutzers wiederherstellen
  (if (tblsearch "DIMSTYLE" oldDimStyle)
    (command "_.DIMSTYLE" "_Restore" oldDimStyle)
  )
  
  (princ)
)