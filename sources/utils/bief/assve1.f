!> @brief ASSEMBLY LOOP FOR A VECTOR.
!!
!! @param[in,out] X      ASSEMBLED VECTOR
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     W      WORK ARRAY WITH A NON ASSEMBLED FORM OF THE
!!                       RESULT
!! @param[in]     NELEM  NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     NELMAX FIRST DIMENSION OF IKLE AND W
!! @param[in]     LV     VECTOR LENGTH OF THE COMPUTER
!! @param[in]     MSK    IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL MASKING OF ELEMENTS
!!                       =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     SHIFT SHIFT APPLIED TO THE NODE NUMBER IN THE ASSEMBLY
      SUBROUTINE ASSVE1
     &(X, IKLE,W, NELEM,NELMAX,LV,MSK,MASKEL,SHIFT)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(*)
      INTEGER         , INTENT(IN)    :: NELEM,NELMAX,LV
      INTEGER         , INTENT(IN)    :: IKLE(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: W(NELMAX),MASKEL(*)
      LOGICAL         , INTENT(IN)    :: MSK
      INTEGER,OPTIONAL, INTENT(IN)    :: SHIFT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IB
!
      INTRINSIC MIN
!
!-----------------------------------------------------------------------
! LOOP IN SCALAR MODE (LV=1) OR WITH FORCED VECTORISATION
!-----------------------------------------------------------------------
!
      IF (PRESENT(SHIFT).AND.(LV.NE.1)) THEN
        WRITE(LU,*) 'SHIFT NOT ALLOWED UB VECTOR MODE'
        CALL PLANTE(1)
      ENDIF  

!  WITH MASKING
!
      IF(MSK) THEN
!
      IF(LV.EQ.1) THEN
!
!  SCALAR MODE
!
        IF (PRESENT(SHIFT)) THEN
          DO IELEM = 1 , NELEM
            X(IKLE(IELEM)+SHIFT) = X(IKLE(IELEM)+SHIFT) + 
     &      W(IELEM) * MASKEL(IELEM)
          ENDDO ! IELEM
        ELSE
          DO IELEM = 1 , NELEM
            X(IKLE(IELEM)) = X(IKLE(IELEM)) + W(IELEM) * MASKEL(IELEM)
          ENDDO ! IELEM
        ENDIF        
!
      ELSE
!
!  VECTOR MODE
!
      DO IB = 1,(NELEM+LV-1)/LV
!VOCL LOOP,NOVREC
!DIR$ IVDEP
      DO IELEM = 1+(IB-1)*LV , MIN(NELEM,IB*LV)
        X(IKLE(IELEM)) = X(IKLE(IELEM)) + W(IELEM) * MASKEL(IELEM)
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!  WITHOUT MASKING
!
      ELSE
!
      IF(LV.EQ.1) THEN
!
!  SCALAR MODE
!
        IF (PRESENT(SHIFT)) THEN
          DO IELEM = 1 , NELEM
            X(IKLE(IELEM)+SHIFT) = X(IKLE(IELEM)+SHIFT) + W(IELEM)
          ENDDO ! IELEM
        ELSE
          DO IELEM = 1 , NELEM
            X(IKLE(IELEM)) = X(IKLE(IELEM)) + W(IELEM)
          ENDDO ! IELEM
        ENDIF
!
      ELSE
!
!  VECTOR MODE
!
      DO IB = 1,(NELEM+LV-1)/LV
!VOCL LOOP,NOVREC
!DIR$ IVDEP
      DO IELEM = 1+(IB-1)*LV , MIN(NELEM,IB*LV)
        X(IKLE(IELEM)) = X(IKLE(IELEM)) + W(IELEM)
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
