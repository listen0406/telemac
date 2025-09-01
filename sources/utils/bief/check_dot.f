!> @brief IN PARALLEL MODE, PRINTS THE EUCLIDIAN NORM OF A VECTOR,
!!        WHICH HAS NOT BEEN ASSEMBLED WITH PARCOM. E.G. A RIGHT
!!        HAND SIDE BEFORE CALLING SOLVE.
!!
!! @param[in]     X     THE BIEF_OBJ STRUCTURE WITH THE VECTOR
!! @param[in,out] T     A WORK BIEF_OBJ STRUCTURE
!! @param[in]     TEXTE A TEXT TO BE PRINTED
!! @param[in]     MESH  MESH STRUCTURE
      SUBROUTINE CHECK_DOT
     &(X,T,TEXTE,MESH)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=*) :: TEXTE
      TYPE(BIEF_OBJ)   :: X,T
      TYPE(BIEF_MESH)  :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL OS('X=Y     ',X=T,Y=X)
      IF(NCSIZE.GT.1) CALL PARCOM(T,2,MESH)
      WRITE(LU,*) TEXTE,'=',P_DOTS(T,T,MESH)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
