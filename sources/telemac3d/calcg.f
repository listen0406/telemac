!> @brief CALLED WHEN MODELLING THE INFLUENCE OF
!!        TURBULENCE ON THE SETTLING VELOCITY.
!!
!! @param[in]     TRAV2  WORK ARRAYS
!! @param[in,out] TRAV3  WORK ARRAYS
!! @param[in]     UETCAR USTAR**2
!! @param[in]     NPOIN2 NUMBER OF POINTS IN THE 2D MESH
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH OF PRISMS
      SUBROUTINE CALCG
     & (TRAV2,TRAV3,UETCAR,NPOIN2,NPLAN)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NPOIN2,NPLAN
      DOUBLE PRECISION, INTENT(IN)    :: UETCAR(NPOIN2)
      DOUBLE PRECISION, INTENT(IN)    :: TRAV2(NPOIN2*NPLAN)
      DOUBLE PRECISION, INTENT(INOUT) :: TRAV3(NPOIN2*NPLAN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN2,IPLAN
!
!=======================================================================
!
!     COMPUTES AUBORF IN TRAV1
!
      DO IPOIN2 = 1,NPOIN2
!
!        ACCORDING TO RICHARD SOULSBY (HRW):
!        G=SQRT(EPSILON/NU) AND EPSILON=(TAU/RHO)*(DU/DZ)
!        THEN G COULD BE ALSO SQRT(NUZ/NU)*DU/DZ
!
!
!                              USTAR**2 * DU/DZ
!        COMPUTES  G  =  SQRT( --------------------- ) : TRAV3
!                                     NU
!
        DO IPLAN = 1,NPLAN
          TRAV3(IPOIN2+(IPLAN-1)*NPOIN2) =
     &        SQRT(UETCAR(IPOIN2)*1.D06*TRAV2(IPOIN2+(IPLAN-1)*NPOIN2))
!
        ENDDO
!
      ENDDO
!
!=======================================================================
!
      RETURN
      END
