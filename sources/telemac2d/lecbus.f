!> @brief READS THE DATA FOR CULVERTS/TUBES/BRIDGES.
!!
!! @param[in,out] RELAXB  RELAXATION COEFFICIENT
!! @param[in]     NBUSE   NUMBER OF CULVERTS
!! @param[in,out] ENTBUS  INDICES OF ENTRY OF CULVERTS IN GLOBAL NUMBERING
!! @param[in,out] SORBUS  INDICES OF CULVERTS EXITS IN GLOBAL MESH NUMBERING
!! @param[in,out] LRGBUS  WIDTH OF CULVERTS
!! @param[in,out] HAUBUS  HEIGHT OF CULVERTS
!! @param[in,out] CLPBUS  INTEGER FLAG FOR FLOW DIRECTION (VALVE)
!!                        0 - BOTH DIRECTIONS
!!                        1 - ONLY FROM ENTRY TO EXIT
!!                        2 - ONLY FROM EXIT TO ENTRY
!!                        3 - NO FLOW
!! @param[in,out] ALTBUS  ELEVATION OF ENTRY AND EXIT OF CULVERTS
!! @param[in,out] CSBUS   HEAD LOSS COEFFICIENT WHEN WORKING AS AN OUTFLOW
!! @param[in,out] CEBUS   HEAD LOSS COEFFICIENT WHEN WORKING AS AN INFLOW
!! @param[in,out] ANGBUS  ANGLE OF CULVERTS WITH AXIS OX
!!                        AUTOMATICALLY COMPUTED BY DEFAULT
!! @param[in,out] LBUS    LINEAR HEAD LOSS OF CULVERTS
!! @param[in]     IFIC    LOGICAL UNIT OF CULVERTS DATA FILE
!! @param[in]     MESH    MESH STRUCTURE
!! @param[in,out] CV      HEAD LOSS COEFFICIENT OF VALVE
!! @param[in,out] C56     COEFFICIENT TO DIFFERENTIATE BETWEEN FLOW TYPE 5
!!                        AND 6
!! @param[in,out] CV5     CORRECTION COEFFICIENT FOR FLOW TYPE 5
!! @param[in,out] C5      CORRECTION COEFFICIENT FOR FLOW TYPE 5
!! @param[in,out] CTRASH  HEAD LOSS COEFFICIENT FOR TRASH SCREEN
!! @param[in,out] FRICBUS MANNING COEFFICIENT FOR WATER FLOWING
!!                        OVER CULVERT MATERIAL
!! @param[in,out] LONGBUS LENGTH OF CULVERTS
!! @param[in,out] CIRC    CULVERT ROUND (=1) OR RECTANGULAR (=0)
!! @param[in,out] DELBUS  ANGLE OF THE PIPES WITH THE VERTICAL
!! @param[in,out] AABUS   HORIZONTAL ANGLE OF THE PIPE USER DEFINED OR
!!                        CALCULATED BASED ON THE MESH
      SUBROUTINE LECBUS
     &(RELAXB,NBUSE,ENTBUS,SORBUS,LRGBUS,HAUBUS,CLPBUS,
     & ALTBUS,CSBUS,CEBUS,ANGBUS,LBUS,IFIC,MESH,
     & CV,C56,CV5,C5,CTRASH,FRICBUS,LONGBUS,CIRC,DELBUS,
     & AABUS)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_MAX_ARRAY,P_MIN_ARRAY
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN)    :: IFIC,NBUSE
      INTEGER          , INTENT(INOUT) :: ENTBUS(NBUSE),SORBUS(NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: RELAXB
      DOUBLE PRECISION , INTENT(INOUT) :: HAUBUS(NBUSE,2),LRGBUS(NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: ALTBUS(NBUSE,2)
      DOUBLE PRECISION , INTENT(INOUT) :: ANGBUS(NBUSE,2)
      DOUBLE PRECISION , INTENT(INOUT) :: CEBUS(NBUSE,2),CSBUS(NBUSE,2)
      DOUBLE PRECISION , INTENT(INOUT) :: LBUS(NBUSE)
      INTEGER          , INTENT(INOUT) :: CLPBUS(NBUSE),CIRC(NBUSE)
      TYPE(BIEF_MESH)  , INTENT(IN)    :: MESH
      DOUBLE PRECISION , INTENT(INOUT) :: CV(NBUSE),C56(NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: CV5(NBUSE),C5(NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: CTRASH(NBUSE),FRICBUS(NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: LONGBUS(NBUSE)
      DOUBLE PRECISION , INTENT(INOUT) :: DELBUS(NBUSE,2)
      INTEGER          , INTENT(INOUT) :: AABUS(NBUSE)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,NUMBUSE
!
      DOUBLE PRECISION XSOR,YSOR,XENT,YENT
      DOUBLE PRECISION ANG1,ANG2
      DOUBLE PRECISION DX,DY,ANG,CE1,CE2,CS1,CS2
      DOUBLE PRECISION HAU1,HAU2,ALT1,ALT2
      DOUBLE PRECISION DELTA1,DELTA2
      DOUBLE PRECISION TMP(4), G_TMP_MAX(4), G_TMP_MIN(4)
!
      DOUBLE PRECISION PI
      DOUBLE PRECISION, PARAMETER:: EPSL=1.D-12
      INTRINSIC     SIGN
!
!-----------------------------------------------------------------------
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!-----------------------------------------------------------------------
!
      READ(IFIC,*,END=900)
      READ(IFIC,*,ERR=998) RELAXB,NUMBUSE
      READ(IFIC,*,END=900)
!
      IF (NUMBUSE.NE.NBUSE) THEN
        WRITE(LU,*) 'LECBUS: NUMBER OF CULVERTS:',NUMBUSE
        WRITE(LU,*) '        DIFFERENT FROM THE ONE GIVEN IN THE'
        WRITE(LU,*) '        STEERING FILE: ',NBUSE
        CALL PLANTE(1)
        STOP
      ENDIF
!
      DO N=1,NBUSE
        READ(IFIC,*,ERR=997) ENTBUS(N),SORBUS(N),
     &                       CE1,CE2,CS1,CS2,
     &                       LRGBUS(N),HAU1,
     &                       CLPBUS(N),LBUS(N),
     &                       ALT1,ALT2,
     &                       CV(N),C56(N),CV5(N),
     &                       C5(N),CTRASH(N),HAU2,
     &                       FRICBUS(N),LONGBUS(N),CIRC(N),
     &                       DELTA1,DELTA2,ANG1,ANG2,AABUS(N)
        CEBUS(N,1)=CE1
        CEBUS(N,2)=CE2
        CSBUS(N,1)=CS1
        CSBUS(N,2)=CS2
        HAUBUS(N,1)=HAU1
        HAUBUS(N,2)=HAU2
        ALTBUS(N,1)=ALT1
        ALTBUS(N,2)=ALT2
        DELBUS(N,1) = DELTA1*PI/180.D0
        DELBUS(N,2) = DELTA2*PI/180.D0
!
!       IN // GLOBAL VALUES REPLACED BY THE LOCAL VALUES FOR FURTHER USE
        ENTBUS(N)=GLOBAL_TO_LOCAL_POINT(ENTBUS(N),MESH)
        SORBUS(N)=GLOBAL_TO_LOCAL_POINT(SORBUS(N),MESH)
!
!       DIRECTION OF FLOW SET BASED ON THE MESH
        IF(ENTBUS(N).GT.0) THEN
          XENT=MESH%X%R(ENTBUS(N))
          YENT=MESH%Y%R(ENTBUS(N))
        ELSE
          XENT=0.D0
          YENT=0.D0
        ENDIF
        IF(SORBUS(N).GT.0) THEN
          XSOR=MESH%X%R(SORBUS(N))
          YSOR=MESH%Y%R(SORBUS(N))
        ELSE
          XSOR=0.D0
          YSOR=0.D0
        ENDIF
        IF(NCSIZE.GT.1) THEN
          TMP(1) = XENT
          TMP(2) = YENT
          TMP(3) = XSOR
          TMP(4) = YSOR
          CALL P_MIN_ARRAY(TMP, 4, G_TMP_MIN)
          CALL P_MAX_ARRAY(TMP, 4, G_TMP_MAX)
          XENT=G_TMP_MAX(1)+G_TMP_MIN(1)
          YENT=G_TMP_MAX(2)+G_TMP_MIN(2)
          XSOR=G_TMP_MAX(3)+G_TMP_MIN(3)
          YSOR=G_TMP_MAX(4)+G_TMP_MIN(4)
        ENDIF
        IF (AABUS(N).EQ.1) THEN
          DX  = XSOR-XENT
          DY  = YSOR-YENT
          ANG = ATAN(DY/SIGN(MAX(ABS(DX),EPSL),DX))
          ANGBUS(N,1) = ANG
          ANGBUS(N,2) = ANG
!       DIRECTION OF FLOW SET BASED ON THE DATA FILE
        ELSE
          ANGBUS(N,1) = ANG1*PI/180.D0
          ANGBUS(N,2) = ANG2*PI/180.D0
        ENDIF
      ENDDO !  N
!
      GO TO 1000
!
!-----------------------------------------------------------------------
!     ERROR MESSAGES
!-----------------------------------------------------------------------
!
998   CONTINUE
      WRITE(LU,*) 'LECBUS: READ ERROR ON THE'
      WRITE(LU,*) '        CULVERTS DATA FILE'
      WRITE(LU,*) '        AT LINE 2'
      CALL PLANTE(1)
      STOP
!
997   CONTINUE
      WRITE(LU,*) 'LECBUS: READ ERROR ON THE'
      WRITE(LU,*) '        CULVERTS DATA FILE'
      WRITE(LU,*) '        FOR CULVERT NUMBER ',N
      WRITE(LU,*) '        THE DATA CANNOT BE READ'
      CALL PLANTE(1)
      STOP
!
900   CONTINUE
      WRITE(LU,*) 'LECBUS: READ ERROR ON THE'
      WRITE(LU,*) '        CULVERTS DATA FILE'
      WRITE(LU,*) '        UNEXPECTED END OF FILE'
      CALL PLANTE(1)
      STOP
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
