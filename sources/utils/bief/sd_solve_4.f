!> @brief DIRECT RESOLUTION OF A SYSTEM 2 X 2 WITH
!!        MINIMUM DEGREE PERMUTATION AND LDLT DECOMPOSITION.
!!        FROM SEGMENT STORAGE TO COMPACT STORAGE (MORSE).
!!
!! @note IMPORTANT: INSPIRED FROM PACKAGE CMLIB3 - YALE UNIVERSITE-YSMP
!!
!! @param[in]     NPOIN   NUMBER OF POINTS
!! @param[in]     NSEGB   NUMBER OF SEGMENTS
!! @param[in]     GLOSEGB GLOBAL NUMBER OF SEGMENT OF A SUB-MATRIX
!! @param[in]     DAB1
!! @param[in]     DAB2
!! @param[in]     DAB3
!! @param[in]     DAB4
!! @param[in]     XAB1    OFF-DIAGONAL TERMS OF SUBMATRIX 1
!! @param[in]     XAB2    OFF-DIAGONAL TERMS OF SUBMATRIX 2
!! @param[in]     XAB3    OFF-DIAGONAL TERMS OF SUBMATRIX 3
!! @param[in]     XAB4    OFF-DIAGONAL TERMS OF SUBMATRIX 4
!! @param[in,out] XX1     SOLUTION OF THE FIRST SUB-SYSTEM
!! @param[in,out] XX2     SOLUTION OF THE SECOND SUB-SYSTEM
!! @param[in]     CVB1    SECOND MEMBER OF THE FIRST SUB-SYSTEM
!! @param[in]     CVB2    SECOND MEMBER OF THE SECOND SUB-SYSTEM
!! @param[in]     INFOGR  IF, YES INFORMATIONS ON LISTING
!! @param[in]     TYPEXT1 TYPE OF MATRIX STORAGE : BLOCK 1
!! @param[in]     TYPEXT2 TYPE OF MATRIX STORAGE : BLOCK 2
!! @param[in]     TYPEXT3 TYPE OF MATRIX STORAGE : BLOCK 3
!! @param[in]     TYPEXT4 TYPE OF MATRIX STORAGE : BLOCK 4
      SUBROUTINE SD_SOLVE_4
     &(NPOIN,NSEGB,GLOSEGB,DAB1,DAB2,DAB3,DAB4,XAB1,XAB2,XAB3,XAB4,
     & XX1,XX2,CVB1,CVB2,INFOGR,TYPEXT1,TYPEXT2,TYPEXT3,TYPEXT4)
!
      USE BIEF, EX_SD_SOLVE_4 => SD_SOLVE_4
      USE DECLARATIONS_TELEMAC, ONLY : GLOSEG4_SS4,DA_SS4,XA_SS4,
     &                                 RHS_SS4,XINC_SS4,SIZE_GLOSEG4,
     &                                 SIZE_DA,SIZE_XA,SIZE_RHS,
     &                                 SIZE_XINC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,NSEGB
      INTEGER, INTENT(IN) :: GLOSEGB(NSEGB*2)
      LOGICAL, INTENT(IN) :: INFOGR
      DOUBLE PRECISION, INTENT(IN)    :: DAB1(NPOIN),DAB2(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: DAB3(NPOIN),DAB4(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: XAB1(*),XAB2(*)
      DOUBLE PRECISION, INTENT(IN)    :: XAB3(*),XAB4(*)
      DOUBLE PRECISION, INTENT(INOUT) :: XX1(NPOIN),XX2(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: CVB1(NPOIN),CVB2(NPOIN)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT1,TYPEXT2
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT3,TYPEXT4
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NPBLK,NSEGBLK,I
!
!-----------------------------------------------------------------------
!
      NPBLK=NPOIN*2
      NSEGBLK=4*NSEGB+NPOIN
!
      IF(SIZE_GLOSEG4.EQ.0) THEN
        ALLOCATE(GLOSEG4_SS4(2*NSEGBLK))
        SIZE_GLOSEG4=    2*NSEGBLK
      ELSEIF(            2*NSEGBLK.GT.SIZE_GLOSEG4) THEN
        DEALLOCATE(GLOSEG4_SS4)
        ALLOCATE(GLOSEG4_SS4(2*NSEGBLK))
        SIZE_GLOSEG4=    2*NSEGBLK
      ENDIF
      IF(SIZE_DA.EQ.0) THEN
        ALLOCATE(DA_SS4(NPBLK))
        SIZE_DA=    NPBLK
      ELSEIF(       NPBLK.GT.SIZE_DA) THEN
        DEALLOCATE(DA_SS4)
        ALLOCATE(DA_SS4(NPBLK))
        SIZE_DA=    NPBLK
      ENDIF
      IF(SIZE_XA.EQ.0) THEN
        ALLOCATE(XA_SS4(2*NSEGBLK))
        SIZE_XA=    2*NSEGBLK
      ELSEIF(       2*NSEGBLK.GT.SIZE_XA) THEN
        DEALLOCATE(XA_SS4)
        ALLOCATE(XA_SS4(2*NSEGBLK))
        SIZE_XA=    2*NSEGBLK
      ENDIF
      IF(SIZE_RHS.EQ.0) THEN
        ALLOCATE(RHS_SS4(NPBLK))
        SIZE_RHS=    NPBLK
      ELSEIF(        NPBLK.GT.SIZE_RHS) THEN
        DEALLOCATE(RHS_SS4)
        ALLOCATE(RHS_SS4(NPBLK))
        SIZE_RHS=    NPBLK
      ENDIF
      IF(SIZE_XINC.EQ.0) THEN
        ALLOCATE(XINC_SS4(NPBLK))
        SIZE_XINC=    NPBLK
      ELSEIF(         NPBLK.GT.SIZE_XINC) THEN
        DEALLOCATE(XINC_SS4)
        ALLOCATE(XINC_SS4(NPBLK))
        SIZE_XINC=    NPBLK
      ENDIF
!
!-----------------------------------------------------------------------
!
!     1. SECOND MEMBER OF THE SYSTEM
!     ===========================
!
      DO I=1,NPOIN
        RHS_SS4(I)      = CVB1(I)
        RHS_SS4(I+NPOIN)= CVB2(I)
      ENDDO
!
!     2. BUILDS SEGMENT STORAGE MATRIX BLOCK (OF 4)
!     =====================================================
!
      CALL SD_STRSG4(NPOIN,NSEGB,GLOSEGB,NSEGBLK,GLOSEG4_SS4)
!
      CALL SD_FABSG4(NPOIN,NSEGB,DAB1,DAB2,DAB3,DAB4,
     &               XAB1,XAB2,XAB3,XAB4,NPBLK,NSEGBLK,DA_SS4,XA_SS4,
     &               TYPEXT1,TYPEXT2,TYPEXT3,TYPEXT4)
!
!     3. SOLVES LIKE A STANDARD SYMMETRICAL MATRIX
!     ==================================================
!
!     HERE TYPEXT1 IS TENTATIVE ACTUALLY IT WOULD BE BETTER TO
!     DECLARE THE SYSTEM AS ALWAYS NON-SYMMETRIC
!
      CALL SD_SOLVE_1(NPBLK,NSEGBLK,GLOSEG4_SS4,NSEGBLK,DA_SS4,XA_SS4,
     &                XINC_SS4,RHS_SS4,INFOGR,TYPEXT1)
!
!     4. RECOVERS THE UNKNOWNS
!     =============================
!
      DO I=1,NPOIN
        XX1(I) = XINC_SS4(I)
        XX2(I) = XINC_SS4(I+NPOIN)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
