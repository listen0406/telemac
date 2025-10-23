!> @brief SMOOTHES NEGATIVE DEPTHS AND COMPUTES CORRESPONDING
!!        FLUXES IN THE EQUATION OF CONTINUITY.
!!
!! @param[in,out] VEC      VECTOR TO BE FILTERED
!! @param[in,out] T1       WORK ARRAY IN A BIEF_OBJ STRUCTURE
!! @param[in,out] MESH
!! @param[in]     MSK      IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL   MASKING OF ELEMENTS
!!                         =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     N        OPERATION WILL BE REPEATED N TIMES
!! @param[in,out] FLODEL   FLUXES ALONG SEGMENTS
!! @param[in]     YAFLODEL LOGICAL INDICATING IF FLODEL MUST BE UPDATED
!! @param[in]     DT       TIME STEP IN SECONDS
!! @param[in,out] W1       WORK ARRAY
!! @param[in]     UNSV2D   1/(INTEGRAL OF TEST FUNCTIONS)
      SUBROUTINE FILTER_H
     &(VEC,T1,MESH,MSK,MASKEL,N,FLODEL,YAFLODEL,DT,W1,UNSV2D)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: N
      DOUBLE PRECISION, INTENT(IN)  :: DT
      LOGICAL, INTENT(IN)           :: MSK,YAFLODEL
      TYPE(BIEF_MESH), INTENT(INOUT):: MESH
      TYPE(BIEF_OBJ), INTENT(INOUT) :: VEC,T1,FLODEL,W1
      TYPE(BIEF_OBJ), INTENT(IN)    :: MASKEL,UNSV2D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,NELEM
!
!-----------------------------------------------------------------------
!
      IF(YAFLODEL) CALL OV('X=C     ', X=W1%R, C=0.D0,
     &                     DIM1=3*MESH%NELMAX)
!
      DO I=1,N
!
!-----------------------------------------------------------------------
!
!     COMPUTES FLUXES DUE TO SMOOTHING (SEE RELEASE NOTES 5.9)
!
      IF(YAFLODEL) THEN
        NELEM=MESH%NELEM
        CALL SMOOTHING_FLUX(-1.D0/DT,VEC,VEC%R,MESH%SURFAC%R,
     &                      MESH%IKLE%I(      1  :  NELEM),
     &                      MESH%IKLE%I(NELEM+1  :2*NELEM),
     &                      MESH%IKLE%I(2*NELEM+1:3*NELEM),
     &                      NELEM,MESH%NELMAX,W1%R)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     COMPUTES THE MATRIX/VECTOR PRODUCT OF MASS X VEC
!
      CALL VECTOR(T1 ,'=','MASVEC          ',VEC%ELM,
     &            1.D0,VEC,VEC,VEC,VEC,VEC,VEC,MESH,MSK,MASKEL)
      IF(NCSIZE.GT.1) CALL PARCOM(T1,2,MESH)
!
!-----------------------------------------------------------------------
!
!     DIVIDES BY THE MASS OF THE BASES: F = M * F / (ASSEMBLED M)
!
      CALL OS('X=YZ    ',X=VEC,Y=T1,Z=UNSV2D)
!
!-----------------------------------------------------------------------
!
      ENDDO ! I
!
!     TAKES FLUXES DUE TO THE SMOOTHING OF NEGATIVE DEPTHS INTO ACCOUNT
!     FLODEL NOT INITIALISED
!
      IF(YAFLODEL) THEN
!
        CALL FLUX_EF_VF(FLODEL%R,W1%R,MESH%NSEG,MESH%NELEM,MESH%NELMAX,
     &                  MESH%ELTSEG%I,MESH%ORISEG%I,
     &                  MESH%IKLE%I,.FALSE.,0)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
