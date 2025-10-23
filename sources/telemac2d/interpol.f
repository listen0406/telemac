!> @brief COMPUTES RO = -B/2A, MINIMUM OF THE FUNCTION :
!!        A * (RO**2) + B * RO +C.
!!
!! @param[in,out] RO     COEFFICIENT OF DESCENT
!! @param[in]     R02    COEFFICIENT CORRESPONDING TO JCOUT2
!! @param[in]     R03    COEFFICIENT CORRESPONDING TO JCOUT3
!! @param[in]     JCOUT1 J(RO)
!! @param[in]     JCOUT2 COST FUNCTION AT R02
!! @param[in]     JCOUT3 COST FUNCTION AT R03
      SUBROUTINE INTERPOL
     &(RO,R02,R03,JCOUT1,JCOUT2,JCOUT3)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION , INTENT(IN)    :: R02,R03,JCOUT1,JCOUT2,JCOUT3
      DOUBLE PRECISION , INTENT(INOUT) :: RO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION COEFA,COEFB
      DOUBLE PRECISION ROMAX
!
      INTRINSIC ABS
!
!-----------------------------------------------------------------------
!
      COEFA = ((JCOUT1*(R02-R03))+(R03*JCOUT2)-(JCOUT3*R02))/(R02*R03
     &     *(R02-R03))
!
      COEFB = ((-JCOUT1*((R02*R02)-(R03*R03)))-(JCOUT2*R03*R03)
     &     + (JCOUT3*R02*R02))/(R02*R03*(R02-R03))
!
      IF(COEFA.LE.0.D0) THEN
        WRITE(LU,*) 'INTERPOL : COEFFICIENT A LESS THAN ZERO:',COEFA
        CALL PLANTE(1)
        STOP
      ENDIF
!
      RO = - COEFB / (2.D0 * COEFA)
!
!     CAPS THE VALUE OF RO :
!
      IF(ABS(R02).GE.ABS(R03)) THEN
        ROMAX = 2.D0*R02
      ELSEIF(ABS(R03).GE.ABS(R02)) THEN
        ROMAX = 2.D0*R03
      ENDIF
!
      IF(ABS(RO).GT.ABS(ROMAX)) THEN
        WRITE(LU,*) 'INTERPOL : LIMIT VALUE OF RHO'
        RO = ROMAX
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
