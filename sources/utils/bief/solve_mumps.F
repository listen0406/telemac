!> @brief CALLS THE DIRECT SOLVER MUMPS
!!        IF MUMPS IS NOT INSTALLED : EMPTY SUBROUTINES ARE USED INSTEAD.
!!
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     NSEGB  NUMBER OF SEGMENTS
!! @param[in]     GLOSEG NUMEROS GLOBAUX DES POINTS DES SEGMENTS
!! @param[in]     MAXSEG MAXIMUM NUMBER OF SEGMENTS
!! @param[in,out] DA     DIAGONALE DE LA MATRICE
!! @param[in,out] XA     TERMES EXTRA-DIAGONAUX DE LA MATRICE
!! @param[in,out] XINC   SOLUTION
!! @param[in,out] RHS    SECOND MEMBRE
!! @param[in]     INFOGR IF, YES INFORMATIONS ON LISTING
!! @param[in]     TYPEXT TYPE OF MATRIX STORAGE
!! @param[in]     LT
      SUBROUTINE SOLVE_MUMPS
     &(NPOIN,NSEGB,GLOSEG,MAXSEG,DA,XA,XINC,RHS,INFOGR,TYPEXT,LT)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NSEGB,MAXSEG
      INTEGER, INTENT(IN)             :: GLOSEG(MAXSEG,2)
      INTEGER, INTENT(IN)             :: LT
      LOGICAL, INTENT(IN)             :: INFOGR
      DOUBLE PRECISION, INTENT(INOUT) :: XA(*),RHS(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: XINC(NPOIN),DA(NPOIN)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT
!
!-----------------------------------------------------------------------
!
!
#if defined HAVE_MUMPS
#else
      WRITE(LU,2019)
2019  FORMAT(1X,'MUMPS NOT INSTALLED IN THIS SYSTEM',/,1X,
     &     'CHOOSE OTHER METHOD ',///)
      CALL PLANTE(1)
      STOP
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
