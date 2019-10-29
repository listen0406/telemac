!                    *****************
                     SUBROUTINE FHC_ICE2D
!                    *****************
     &(HWI,DH,U,TWW)

      USE DECLARATIONS_KHIONE, ONLY: XNU,CWI1,CIW1,ATA,TC_WT
      IMPLICIT NONE
      DOUBLE PRECISION HWI,DH,U,TWW,RE

! THIS IS TO DETERMINE ICE-WATER HEAT EXCHANGE COEFFICIENT
      RE = U * DH / XNU
      IF(ABS(DH).LE.0.001) THEN
        HWI=1394.0
        RETURN
      ENDIF
!C--- LAMINAR FLOW
      IF(RE.LT.2200.0) THEN
        HWI=ATA*TC_WT/DH
!C--- TURBULENT FLOW
      ELSEIF(TWW.GT.0.0) THEN
!         WATER TEMP.>0.0
        HWI=CWI1*U**0.8/DH**0.2
      ELSE
!         WATER TEMP.<0.0
        HWI=CIW1*U**0.8/DH**0.2
      ENDIF

      RETURN

      END SUBROUTINE FHC_ICE2D
