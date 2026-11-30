;;; ==========================================================================
;;; Track Geometry & Sleeper Quantity Takeoff Utility (AutoCAD / Civil 3D)
;;; Author: Vaduva Iulian Andrei (UTCB - CFDP)
;;; Description: Calculates total 2D/3D alignment length from selected lines,
;;;              polylines, or arcs and estimates sleeper quantities based on
;;;              user-defined spacing (e.g., 1666 sleepers/km -> 0.60 m step).
;;; ==========================================================================

(defun c:TRACKQ (/ ss i ent obj len totalLen spacing sleepers oldEcho)
  (setq oldEcho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (princ "\nSelect railway alignment entities (LINE, LWPOLYLINE, POLYLINE, ARC): ")
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC"))))

  (if ss
    (progn
      (setq totalLen 0.0
            i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vlax-ename->vla-object ent))
        (if (vlax-property-available-p obj 'Length)
          (setq totalLen (+ totalLen (vla-get-Length obj)))
          (if (vlax-property-available-p obj 'ArcLength)
            (setq totalLen (+ totalLen (vla-get-ArcLength obj)))
          )
        )
        (setq i (1+ i))
      )

      (initget 6)
      (setq spacing (getreal "\nEnter sleeper spacing in meters <0.60>: "))
      (if (null spacing)
        (setq spacing 0.60)
      )

      (setq sleepers (fix (+ (/ totalLen spacing) 1.0)))

      (princ "\n--------------------------------------------------")
      (princ (strcat "\nSelected entities     : " (itoa (sslength ss))))
      (princ (strcat "\nTotal track length    : " (rtos totalLen 2 3) " m"))
      (princ (strcat "\nSleeper spacing       : " (rtos spacing 2 2) " m"))
      (princ (strcat "\nEstimated sleepers    : " (itoa sleepers) " pcs"))
      (princ "\n--------------------------------------------------")
    )
    (princ "\nNo valid alignment entities selected.")
  )

  (setvar "CMDECHO" oldEcho)
  (princ)
)

(vl-load-com)
(princ "\n[TRACKQ] Railway alignment & sleeper takeoff loaded. Type TRACKQ to run.")
(princ)
