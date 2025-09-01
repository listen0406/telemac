!> @brief COMPUTES ANGLE TETAP ON THE BOUNDARY FROM THE WAVE INCIDENCE
!!        ON THE DOMAIN
!!
!! @note TETAP is given in degrees, in the interval [0 ; 90]
!!
!! @param[in,out] TETA   ANGLE BETWEEN WAVE DIRECTION AND BOUNDARY NORMAL
!!                       (TETAP)
!! @param[in]     XSGBOR X COMPONENT OF THE NORMAL TO THE BOUNDARY SEGMENT
!! @param[in]     YSGBOR Y COMPONENT OF THE NORMAL TO THE BOUNDARY SEGMENT
!! @param[in]     ADIR   INCIDENCE ANGLE OF WAVES
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
      SUBROUTINE CALTETAP
     &(TETA,XSGBOR,YSGBOR,ADIR,NPTFR)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_ARTEMIS, ONLY : RADDEG, RP,ALFAP,PI
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPTFR
      DOUBLE PRECISION, INTENT(INOUT) :: TETA(NPTFR)
      DOUBLE PRECISION, INTENT(IN) :: ADIR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)  :: XSGBOR(NPTFR,4),YSGBOR(NPTFR,4)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
      DOUBLE PRECISION PSCALA,XNA,YNA,XI,YI,PSCALB,XNB,YNB,TMP,TMPDIR
!
      INTRINSIC COS, SIN
!
!-----------------------------------------------------------------------
!
      DO I=1,NPTFR
!
!       STEP 1 : VECTOR NORMAL TO "THE POINT" (SEGMENT AFTER/BEFORE)
!       ======================================================
!       NORMAL TO SEGMENT AFTER
        XNA=XSGBOR(I,1)
        YNA=YSGBOR(I,1)
!       NORMAL TO SEGMENT BEFORE
        XNB=XSGBOR(I,2)
        YNB=YSGBOR(I,2)
!       NORMALIZATION NOT NECESSARY AS (XSGBOR(K,1),YSGBOR(K,1)) AND
!       (XSGBOR(K,2),YSGBOR(K,2)) ARE ALREADY OF NORM 1
!
!       STEP 2 : VECTOR INCIDENCE AT NODE
!       =========================
        XI=COS(ADIR(I))
        YI=SIN(ADIR(I))
!
!       STEP 3 : ANGLE BETWEEN NORMAL DIRECTION AND INCIDENCE DIRECTION
!       ===============================================================
        PSCALA=XNA*XI+YNA*YI
        PSCALB=XNB*XI+YNB*YI
!       SMALLEST ANGLE BETWEEN NORMAL AND INCIDENCE (0<TETAP<90)
        IF(PSCALA.LT.0D0) THEN
          PSCALA=-PSCALA
        ENDIF
        IF(PSCALB.LT.0D0) THEN
          PSCALB=-PSCALB
        ENDIF
!
!       STEP 4 = TETAP IS GIVEN IN DEGRES
!       =================================
!       CHOOSE OF THE LOWER VALUE OF TETA (SEEMS BETTER AT CORNER CONSIDERING
!       THE PHBOR ROUTINE RULES)

        !check alfap values
        IF(ALFAP%R(I).NE.0.0D0) THEN
          WRITE (LU,*) 'CORRECTION ONLY POSSIBLE FOR ALFAP = 0'
          CALL PLANTE(1)
        ENDIF

        !total teta (in rad)
        TMPDIR = MIN(ACOS(PSCALA),ACOS(PSCALB))
        TMP =  (1.0D0-RP%R(I))/(RP%R(I)+1.0D0)
        !incoming teta (from reflection) in rad
        ! final teta in deg
        TETA(I)=RADDEG*ATAN(TMP/TAN(0.5D0*PI-TMPDIR))
      ENDDO
!=======================================================================
!
      RETURN
      END
