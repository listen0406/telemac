!> @brief CONVERTS A CHARACTER STRING FROM LOWER TO UPPER CASE.
!!
!! @param[in,out] CHAINE CHAINE DE CARACTERES A MODIFIER
      SUBROUTINE MAJUS
     &(CHAINE)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      CHARACTER(LEN=26) :: STMAJ,STMIN
      CHARACTER(LEN=*) CHAINE
!
      INTEGER I,IPOS
!
      INTRINSIC LEN,INDEX
!
      PARAMETER ( STMAJ = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ' )
      PARAMETER ( STMIN = 'abcdefghijklmnopqrstuvwxyz' )
!
!----------------------------------------------------------------------
!
      DO I=1,LEN(CHAINE)
!
      IPOS=INDEX(STMIN,CHAINE(I:I))
      IF(IPOS.NE.0) CHAINE(I:I)=STMAJ(IPOS:IPOS)
!
      ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
