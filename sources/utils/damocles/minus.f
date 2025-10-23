!> @brief CONVERTS A CHARACTER STRING FROM UPPER TO LOWER CASE.
!!
!! @param[in,out] CHAINE CHAINE DE CARACTERES A MODIFIER
      SUBROUTINE MINUS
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
      IPOS=INDEX(STMAJ,CHAINE(I:I))
      IF(IPOS.NE.0) CHAINE(I:I)=STMIN(IPOS:IPOS)
!
      ENDDO ! I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
