!> @brief ASSEMBLES MATRICES EXTRA-DIAGONAL TERMS
!!        IN THE CASE OF EDGE-BASED STORAGE.
!!        CASE OF LINEAR-LINEAR ELEMENT
!!        AND NON SYMMETRICAL MATRIX.
!!
!! @param[in,out] XM      ASSEMBLED OFF-DIAGONAL TERMS XA12,23,31
!! @param[in]     NSEG1   NUMBER OF SEGMENTS (HERE JOINING LINEAR POINTS)
!! @param[in,out] XMT     ELEMENT BY ELEMENT STORAGE OF MATRIX
!! @param[in]     DIM1XMT
!! @param[in,out] DIM2XMT
!! @param[in]     NELMAX  FIRST DIMENSION OF IKLE AND W
!! @param[in]     NELEM   NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     STOXMT
!! @param[in]     ELTSEG1 FIRST SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG2 SECOND SEGMENT OF A TRIANGLE
!! @param[in]     ELTSEG3 THIRD SEGMENT OF A TRIANGLE
!! @param[in]     ORISEG1 ORIENTATION OF SEGMENT 1 OF TRIANGLE
!! @param[in]     ORISEG2 ORIENTATION OF SEGMENT 2 OF TRIANGLE
!! @param[in]     ORISEG3 ORIENTATION OF SEGMENT 3 OF TRIANGLE
      SUBROUTINE AS3_1111_Q
     &(XM,NSEG1,XMT,DIM1XMT,DIM2XMT,NELMAX,NELEM,STOXMT,
     & ELTSEG1,ELTSEG2,ELTSEG3,ORISEG1,ORISEG2,ORISEG3)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NELMAX,NELEM,NSEG1
      INTEGER         , INTENT(IN)    :: DIM1XMT,DIM2XMT,STOXMT
      INTEGER         , INTENT(IN)    :: ELTSEG1(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG2(NELMAX)
      INTEGER         , INTENT(IN)    :: ELTSEG3(NELMAX)
      INTEGER         , INTENT(IN)    :: ORISEG1(NELMAX)
      INTEGER         , INTENT(IN)    :: ORISEG2(NELMAX)
      INTEGER         , INTENT(IN)    :: ORISEG3(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: XMT(DIM1XMT,DIM2XMT)
      DOUBLE PRECISION, INTENT(INOUT) :: XM(NSEG1,2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ISEG,IELEM
!
!-----------------------------------------------------------------------
!
!  INITIALISES
!
      DO ISEG = 1 , NSEG1
        XM(ISEG,1) = 0.D0
        XM(ISEG,2) = 0.D0
      ENDDO
!
!  ASSEMBLES
!
      IF(STOXMT.EQ.1) THEN
!
      DO IELEM = 1,NELEM
!         TERM 12
          XM(ELTSEG1(IELEM),  ORISEG1(IELEM))
     &  = XM(ELTSEG1(IELEM),  ORISEG1(IELEM)) + XMT(IELEM,1)
!         TERM 23
          XM(ELTSEG2(IELEM),  ORISEG2(IELEM))
     &  = XM(ELTSEG2(IELEM),  ORISEG2(IELEM)) + XMT(IELEM,3)
!         TERM 31
          XM(ELTSEG3(IELEM),  ORISEG3(IELEM))
     &  = XM(ELTSEG3(IELEM),  ORISEG3(IELEM)) + XMT(IELEM,5)
!         TERM 21
          XM(ELTSEG1(IELEM),3-ORISEG1(IELEM))
     &  = XM(ELTSEG1(IELEM),3-ORISEG1(IELEM)) + XMT(IELEM,4)
!         TERM 32
          XM(ELTSEG2(IELEM),3-ORISEG2(IELEM))
     &  = XM(ELTSEG2(IELEM),3-ORISEG2(IELEM)) + XMT(IELEM,6)
!         TERM 13
          XM(ELTSEG3(IELEM),3-ORISEG3(IELEM))
     &  = XM(ELTSEG3(IELEM),3-ORISEG3(IELEM)) + XMT(IELEM,2)
      ENDDO
!
!-----------------------------------------------------------------------
!
      ELSEIF(STOXMT.EQ.2) THEN
!
!     ASSEMBLES
!
      DO IELEM = 1,NELEM
!         TERM 12
          XM(ELTSEG1(IELEM),  ORISEG1(IELEM))
     &  = XM(ELTSEG1(IELEM),  ORISEG1(IELEM)) + XMT(1,IELEM)
!         TERM 23
          XM(ELTSEG2(IELEM),  ORISEG2(IELEM))
     &  = XM(ELTSEG2(IELEM),  ORISEG2(IELEM)) + XMT(3,IELEM)
!         TERM 31
          XM(ELTSEG3(IELEM),  ORISEG3(IELEM))
     &  = XM(ELTSEG3(IELEM),  ORISEG3(IELEM)) + XMT(5,IELEM)
!         TERM 21
          XM(ELTSEG1(IELEM),3-ORISEG1(IELEM))
     &  = XM(ELTSEG1(IELEM),3-ORISEG1(IELEM)) + XMT(4,IELEM)
!         TERM 32
          XM(ELTSEG2(IELEM),3-ORISEG2(IELEM))
     &  = XM(ELTSEG2(IELEM),3-ORISEG2(IELEM)) + XMT(6,IELEM)
!         TERM 13
          XM(ELTSEG3(IELEM),3-ORISEG3(IELEM))
     &  = XM(ELTSEG3(IELEM),3-ORISEG3(IELEM)) + XMT(2,IELEM)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      ELSE
        WRITE(LU,*) 'AS3_1111_Q: UNKNOWN STORAGE OF XMT : ',STOXMT
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

