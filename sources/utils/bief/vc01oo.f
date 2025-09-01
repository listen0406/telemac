!> @brief COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!!
!! @verbatim
!!                    /
!!    VEC(I) = XMUL  /    PSI(I) * F  D(OMEGA)
!!                  /OMEGA
!!    PSI(I) IS A BASE OF TYPE P1 SEGMENT
!!    F IS A VECTOR OF TYPE IELMF
!! @endverbatim
!!
!! @warning THE JACOBIAN MUST BE POSITIVE
!!
!! @warning THE RESULT IS IN W IN NOT ASSEMBLED FORM
!!
!! @param[in]     XMUL   MULTIPLICATION COEFFICIENT
!! @param[in]     SF     BIEF_OBJ STRUCTURE OF F
!! @param[in]     F      FUNCTION USED IN THE VECTOR FORMULA
!! @param[in]     LGSEG  LENGTH OF SEGMENTS
!! @param[in]     IKLE1  FIRST POINT OF SEGMENTS
!! @param[in]     IKLE2  SECOND POINT OF SEGMENTS
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in,out] W1     RESULT IN NON ASSEMBLED FORM
!! @param[in,out] W2     RESULT IN NON ASSEMBLED FORM
      SUBROUTINE VC01OO
     &(XMUL,SF,F,LGSEG,IKLE1,IKLE2,NBOR,NELEM,NELMAX,W1,W2)
!
      USE BIEF, EX_VC01OO => VC01OO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX)
      INTEGER, INTENT(IN) :: NBOR(*)
!
      DOUBLE PRECISION, INTENT(INOUT) :: W1(NELMAX),W2(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: LGSEG(*)
      DOUBLE PRECISION, INTENT(IN)    :: XMUL
!
!     STRUCTURE OF F AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SF
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IELMF
      DOUBLE PRECISION XSUR3,XSUR6,F1,F2,V1,V2
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
!
!-----------------------------------------------------------------------
!
!     F IS CONSTANT BY SEGMENTS
!
      IF(IELMF.EQ.0) THEN
!
      DO IELEM = 1,NELEM
        W1(IELEM) = 0.5D0*XMUL*F(IELEM)*LGSEG(IELEM)
        W2(IELEM) = W1(IELEM)
      ENDDO
!
!-----------------------------------------------------------------------
!
!     F IS LINEAR BY SEGMENTS
!
      ELSEIF(IELMF.EQ.1) THEN
!
      XSUR3 = XMUL/3.D0
      XSUR6 = XMUL/6.D0
!
      DO IELEM = 1,NELEM
        F1 = F(IKLE1(IELEM))
        F2 = F(IKLE2(IELEM))
        V1 = ( F1*XSUR3 + F2*XSUR6 )
        V2 = ( F2*XSUR3 + F1*XSUR6 )
        W1(IELEM) = V1 * LGSEG(IELEM)
        W2(IELEM) = V2 * LGSEG(IELEM)
      ENDDO
!
!-----------------------------------------------------------------------
!
!     F IS LINEAR BY TRIANGLES OR QUADRILATERALS OR QUASI-BUBBLE
!
      ELSEIF(IELMF.EQ.11.OR.IELMF.EQ.12.OR.IELMF.EQ.21) THEN
!
      XSUR3 = XMUL/3.D0
      XSUR6 = XMUL/6.D0
!
      DO IELEM = 1,NELEM
        F1 = F(NBOR(IKLE1(IELEM)))
        F2 = F(NBOR(IKLE2(IELEM)))
        V1 = ( F1*XSUR3 + F2*XSUR6 )
        V2 = ( F2*XSUR3 + F1*XSUR6 )
        W1(IELEM) = V1 * LGSEG(IELEM)
        W2(IELEM) = V2 * LGSEG(IELEM)
      ENDDO
!
!-----------------------------------------------------------------------
!
      ELSE
!
!-----------------------------------------------------------------------
!
        WRITE(LU,101) IELMF,SF%NAME
101     FORMAT(1X,'VC01OO (BIEF) :',/,
     &         1X,'DISCRETIZATION OF F NOT AVAILABLE:',1I6,
     &         1X,'REAL NAME: ',A6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
