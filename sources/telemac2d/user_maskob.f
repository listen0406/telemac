!> @brief FORMALLY REMOVES ELEMENTS FROM THE MESH,
!!        USING THE MASKING ARRAY MASKEL:
!!        - MASKEL = 0.D0 FOR MASKED ELEMENTS
!!        - MASKEL = 1.D0 FOR'NORMAL' ELEMENTS
!!
!! @param[in,out] MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     AT     TIME IN SECONDS
!! @param[in]     LT     CURRENT TIME STEP
      SUBROUTINE USER_MASKOB
     &(MASKEL,X,Y,IKLE,NELEM,NELMAX,NPOIN,AT,LT)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NPOIN,NELMAX,LT
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      DOUBLE PRECISION, INTENT(INOUT) :: MASKEL(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),AT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) 'SUBROUTINE USER_MASKOB HAS TO BE MODIFIED'
      WRITE(LU,*) 'IF ELEMENTS MASKED BY USER = YES'
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
      RETURN
      END
