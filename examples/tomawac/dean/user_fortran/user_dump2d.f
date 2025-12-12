!> @brief USER WRITES OUT WAVE, WIND, CURRENT, BATHYMETRY, ...
!!        VARIABLES AT EACH NODE OF THE MESH.
!!        VARIES SPATIALLY IN 2D (BINARY SELAFIN FORMAT).
!!
!! @param[in]     XF1 VARIANCE DENSITY DIRECTIONAL SPECTRUM
!! @param[in]     NP1 NPOIN2.NDIRE.NF
      SUBROUTINE USER_DUMP2D
     &(XF1, NP1)
!
      USE DECLARATIONS_TOMAWAC
      USE INTERFACE_TOMAWAC, EX_USER_DUMP2D => USER_DUMP2D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NP1
      DOUBLE PRECISION, INTENT(IN) :: XF1(NP1)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION AUX1(NPOIN2),AUX2(NPOIN2)
      DOUBLE PRECISION AUX3(NPOIN2)
!
!-----------------------------------------------------------------------
!
!     ------------------------------- KMOYEN AND QMOUT1
!
      IF(SORLEO(17)) THEN
        CALL KMOYEN(SPRIVE%R,SXK%R,SF%R,NF,NDIRE,
     &              NPOIN2,AUX1,AUX2,AUX3)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
