!> @brief Gives the starting element and the barycentric coordinates of
!!        the head of characteristics.
!!
!! @param[in,out] SHP     BARYCENTRIC COORDINATES OF NODES IN THEIR
!!                        ASSOCIATED ELEMENT "ELT"
!! @param[in,out] SHZ     BARYCENTRIC COORDINATES ON THE VERTICAL
!! @param[in,out] SHF
!! @param[in]     WS      VERTICAL VELOCITY IN TRANSFORMED MESH
!! @param[in]     FS
!! @param[in,out] ELT     2D ELEMENT CHOSEN FOR EVERY POINT
!! @param[in,out] ETA     LEVEL CHOSEN FOR EVERY POINT
!! @param[in,out] FRE
!! @param[in]     IKLE    CONNECTIVITY TABLE
!! @param[in]     ELTCAR  STARTING ELEMENT FOR LINEAR AND QUADRATIC POINTS
!! @param[in,out] NPOIN2
!! @param[in]     NELMAX2 MAXIMUM NUMBER OF 2D ELEMENTS
!! @param[in]     NPLAN   NUMBER OF PLANES
!! @param[in]     JF
!! @param[in]     NF
!! @param[in]     YA4D
      SUBROUTINE GTSH41
     &(SHP,SHZ,SHF,WS,FS,ELT,ETA,FRE,IKLE,ELTCAR,
     & NPOIN2,NELMAX2,NPLAN,JF,NF,YA4D)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN2,NELMAX2,NPLAN,JF,NF
      INTEGER, INTENT(IN)             :: IKLE(NELMAX2,*),ELTCAR(*)
      INTEGER, INTENT(INOUT)          :: ELT(NPOIN2,NPLAN)
      INTEGER, INTENT(INOUT)          :: ETA(NPOIN2,NPLAN)
      INTEGER, INTENT(INOUT)          :: FRE(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(INOUT) :: SHP(3,NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(INOUT) :: SHZ(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(INOUT) :: SHF(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN)    :: WS(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN)    :: FS(NPOIN2,NPLAN)
      LOGICAL         , INTENT(IN)    :: YA4D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IELEM,IPLAN
!
!-----------------------------------------------------------------------
!
!     POINTS IN THE BOTTOM (LIKE GTSH41)
!
      DO I=1,NPOIN2
        IELEM=ELTCAR(I)
        ELT(I,1) = IELEM
        IF(IELEM.NE.0) THEN
          IF(IKLE(IELEM,1).EQ.I) THEN
            SHP(1,I,1)=1.D0
            SHP(2,I,1)=0.D0
            SHP(3,I,1)=0.D0
          ELSEIF(IKLE(IELEM,2).EQ.I) THEN
            SHP(1,I,1)=0.D0
            SHP(2,I,1)=1.D0
            SHP(3,I,1)=0.D0
          ELSEIF(IKLE(IELEM,3).EQ.I) THEN
            SHP(1,I,1)=0.D0
            SHP(2,I,1)=0.D0
            SHP(3,I,1)=1.D0
          ELSE
            WRITE(LU,*) 'PROBLEM IN GTSH41'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF
      ENDDO
!
!     OTHER PLANES
!
      DO IPLAN=2,NPLAN
        DO I=1,NPOIN2
          ELT(I,IPLAN) = ELT(I,1)
          SHP(1,I,IPLAN)=SHP(1,I,1)
          SHP(2,I,IPLAN)=SHP(2,I,1)
          SHP(3,I,IPLAN)=SHP(3,I,1)
        ENDDO
      ENDDO
!
!     NOW ETA AND SHZ, DONE DEPENDING ON THE VERTICAL VELOCITY
!
      DO IPLAN = 1,NPLAN
        DO I=1,NPOIN2
          IF((WS(I,IPLAN).GT.0.D0.AND.IPLAN.NE.1).OR.
     &                                              IPLAN.EQ.NPLAN) THEN
            ETA(I,IPLAN) = IPLAN-1
            SHZ(I,IPLAN) = 1.D0
          ELSE
            ETA(I,IPLAN) = IPLAN
            SHZ(I,IPLAN) = 0.D0
          ENDIF
        ENDDO
      ENDDO
!
!     NOW FRE AND SHF, DONE DEPENDING ON THE FREQUENCY VELOCITY
!
      IF(YA4D) THEN
        DO IPLAN = 1,NPLAN
          DO I=1,NPOIN2
            IF((FS(I,IPLAN).GT.0.D0.AND.JF.NE.1).OR.JF.EQ.NF) THEN
              FRE(I,IPLAN) = JF-1
              SHF(I,IPLAN) = 1.D0
            ELSE
              FRE(I,IPLAN) = JF
              SHF(I,IPLAN) = 0.D0
            ENDIF
          ENDDO
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
