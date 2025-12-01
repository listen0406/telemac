!> @brief ONE STEP OF GRADIENT METHOD.
!!
!! @param[in,out] RO     COEFFICIENT OF THE GRADIENT
!! @param[in]     GRADJ  GRADIENT OF COST FUNCTION (ITERATION K)
!! @param[in]     GRADJN GRADIENT OF COST FUNCTION (ITERATION K-1)
!! @param[in]     JCOUT1 COST FUNCTION
!! @param[in,out] DESC   VECTOR USED TO CHANGE THE SET OF STRICKLERS'
!! @param[in]     NPARAM TOTAL NUMBER OF PARAMETERS TO ESTIMATE
!! @param[in]     OPTID  METHOD 1=GRADIENT, 2=GRADIENT CONJUGUE, 3=LAGRANGE)
!! @param[in]     RSTART IF YES, STARTING FROM SCRATCH
!! @param[in,out] R02    COEFFICIENT IN THE GRADIENT METHOD
!! @param[in,out] R03    COEFFICIENT IN THE GRADIENT METHOD
      SUBROUTINE METGRA
     &(RO,GRADJ,GRADJN,JCOUT1,DESC,NPARAM,OPTID,RSTART,R02,R03)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER , INTENT(IN)             :: NPARAM,OPTID
      DOUBLE PRECISION , INTENT(IN)    :: JCOUT1
      LOGICAL , INTENT(IN)             :: RSTART
      TYPE(BIEF_OBJ) , INTENT(IN)      :: GRADJ,GRADJN
      TYPE(BIEF_OBJ) , INTENT(INOUT)   :: DESC
      DOUBLE PRECISION , INTENT(INOUT) :: R02,R03,RO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
      DOUBLE PRECISION R1,DENOM,GRAD_JN
!
!     COMPUTES THE TRUE GRADIENT (WHICH TAKES THE TRUE NUMBER OF
!                                           PARAMETERS INTO ACCOUNT)
      DENOM=0.D0
      GRAD_JN=0.D0
      DO I = 1,NPARAM
        DENOM  = DENOM + GRADJ%R(I)**2
        GRAD_JN=GRAD_JN+GRADJN%R(I)**2
      ENDDO
!
      IF(DENOM.LT.1.D-12) THEN
        WRITE(LU,*) 'METGRA: GRADIENT TOO SMALL, STOP'
        WRITE(LU,*) 'DENOM = ',DENOM
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!     RO = - JCOUT / GRADJ*GRADJ
!-----------------------------------------------------------------------
!
      IF(OPTID.EQ.1.OR.OPTID.EQ.3.OR.RSTART) THEN
!
        R02 = - JCOUT1 / DENOM
        RO = R02
        R03=0.5D0*R02
!
!       COMPUTES THE DIRECTION OF INITIAL DESCENT
!
        CALL OV('X=Y     ', X=DESC%R, Y=GRADJ%R, DIM1=NPARAM)
!
!-----------------------------------------------------------------------
!
      ELSEIF(OPTID.EQ.2) THEN
!
        R02 = - JCOUT1 / DENOM
!
        R1 = GRAD_JN/DENOM
!
!       COMPUTES THE DIRECTION OF DESCENT
!
        CALL OV('X=Y+CZ  ', X=DESC%R, Y=GRADJ%R, Z=DESC%R, C=R1,
     &          DIM1=NPARAM)
!
        DENOM=0.D0
        DO I=1,NPARAM
          DENOM=DENOM+GRADJ%R(I)*DESC%R(I)
        ENDDO
        R03 = - JCOUT1/DENOM
        RO =R03
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
