!> @brief COMPUTES PROPAGATION DEPTH, I.E. DEPTH IN DIVERGENCE TERM
!!        OF CONTINUITY EQUATION.
!!
!! @param[in,out] HPROP  WATER DEPTH FOR PROPAGATION
!! @param[in]     HN     WATER DEPTH AT TIME T(N)
!! @param[in]     H      WATER DEPTH AT TIME T(N+1)
!! @param[in]     PROLIN KEY-WORD "LINEARISED PROPAGATON"
!! @param[in]     HAULIN MEAN DEPTH FOR LINEARISATION
!! @param[in]     TETA   IMPLICITATION COEFFICIENT ON DEPTH
!! @param[in]     NSOUSI NUMBER OF SUB-ITERATIONS
      SUBROUTINE HPROPA
     &(HPROP ,HN,H,PROLIN,HAULIN,TETA,NSOUSI)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NSOUSI
      LOGICAL, INTENT(IN)           :: PROLIN
      DOUBLE PRECISION, INTENT(IN)  :: TETA,HAULIN
      TYPE(BIEF_OBJ), INTENT(IN)    :: HN,H
      TYPE(BIEF_OBJ), INTENT(INOUT) :: HPROP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(PROLIN) THEN
        CALL OS( 'X=C     ' , X=HPROP , C=HAULIN    )
      ELSEIF(NSOUSI.EQ.1) THEN
        CALL OS( 'X=Y     ' , X=HPROP , Y=HN )
      ELSE
        CALL OS( 'X=CY    ' , X=HPROP , Y=HN , C=1.D0-TETA )
        CALL OS( 'X=X+CY  ' , X=HPROP , Y=H  , C= TETA )
      ENDIF
!
!-----------------------------------------------------------------------
!
!     CLIPS HPROP
!
      IF(.NOT.PROLIN) THEN
        CALL OS('X=+(Y,C)',X=HPROP,Y=HPROP,C=0.D0)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
