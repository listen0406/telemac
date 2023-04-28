!                         ****************
                          MODULE OBSTACLES
!                         ****************
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Module containing all subroutines to deal with the specifics
!+        of obstacles defined as masked or porous areas through which
!+        fluxes are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HR Wallingford
!+        by M.S. TURNBULL together with the author S.E. BOURBAN
!
!details
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE OBS_GEOMETRY, ONLY : OBS_GEO,
     &  SET_OBS_SIDESWAY,SET_OBS_BLOCKAGE,SET_OBS_SURROUND,
     &  ALLOBS_VARIABLE !,
!     &  ,SET_OBS_ALONGWAY
      USE OBS_BREACH
      USE OBS_SLUICE
      USE OBS_WEIR
      USE OBS_BRIDGE
      USE OBS_CLOSURE
      USE OBS_TURBINE
      USE OBS_CULVERT
!
      IMPLICIT NONE
!
      PRIVATE
      PUBLIC :: READ_FIC_OBS_SETTINGS,READ_FIC_OBS_POLYGONS,
     &          SET_OBS_GEOMETRY,
     &          SET_OBS_PROPERTY,GET_OBS_BLOCKAGE,GET_OBS_SOURCES,
     &          WRT_OBS_INFORMATION
!
!======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                       **************************
                        SUBROUTINE GET_OBS_SOURCES
!                       **************************
!
     &( SMH,FU,FV,H,U,V,ZF,GRAV,NPOIN,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: NPOIN,LT
      DOUBLE PRECISION, INTENT(IN) :: AT, GRAV
      DOUBLE PRECISION, INTENT(IN)    :: H(NPOIN),ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: U(NPOIN),V(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FU(NPOIN),FV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN)
!
      INTEGER J,I,IELEM,JPAIR
      INTEGER K,JPOIN,KPOIN,WAVE, PU,PD
      DOUBLE PRECISION HU,HD, QIJ,WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
!          CALL SET_BRC_VAR( J,  )
          CALL GET_BRC_SOURCES( J,AT,LT )
!          OJ = OBS_BRC(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_BRC(J)%GEO%BLOCKEL(I)
!              BLOCKAGE(IELEM) = OBS_BRC(J)%GEO%BLOCKAL(I)
!            ENDDO
!          ENDIF
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          CALL GET_SLU_SOURCES( J,AT,LT )
!          OJ = OBS_SLU(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_SLU(J)%GEO%BLOCKEL(I)
!              BLOCKAGE(IELEM) = OBS_SLU(J)%GEO%BLOCKAL(I)
!            ENDDO
!          ENDIF
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          CALL SET_OBS_VARIABLE( OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,
     &        H,U,V,ZF,NPOIN  )
          CALL GET_WEI_FLOWRATE( J,SMH,FU,FV,H,U,V,ZF,
     &                           GRAV,AT,LT,NPOIN )
        ENDDO
      ENDIF
!
!        DO N=1,N_NGHB_W_NODES
!          IF(WNODES_PROC(N)%NUM_NEIGH.EQ.IPID) GOTO 50
!        ENDDO
!50      CONTINUE
!        DO I=1, WNODES_PROC(N)%NB_NODES
!          IR = WNODES_PROC(N)%NUM_LOC(I)
!          K  = WNODES_PROC(N)%LIST_NODES(I)
!          SMH%R(IR) = SMH%R(IR) + WNODES(K)%QN * UNSV2D%R(IR)
!        SMH(:) = SMH(:) + FLUX_FROM_ESTEL3D(:)*UNSV2D(:)
!        FU1(I)=FU1(I)+(1.D0+K2-H2)*(FXL+FXS)
!        FV1(I)=FV1(I)+(1.D0+K2-H2)*(FYL+FYS)

!          OJ = OBS_WEI(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_WEI(J)%GEO%BLOCKEL(I)
!              BLOCKAGE(IELEM) = OBS_WEI(J)%GEO%BLOCKAL(I)
!            ENDDO
!          ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          CALL GET_BDG_FLOWRATE( J,SMH,FU,FV,H,U,V,ZF,
     &                           GRAV,AT,LT,NPOIN )
        ENDDO
      ENDIF
!
!      IF( N_CLOSURES.GT.0 ) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
        DO J = 1,N_TURBINES
          CALL GET_TBI_SOURCES( J,AT,LT )
!          OJ = OBS_TBI(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_TBI(J)%GEO%BLOCKEL(I)
!              BLOCKAGE(IELEM) = OBS_TBI(J)%GEO%BLOCKAL(I)
!            ENDDO
!          ENDIF
        ENDDO
      ENDIF
!
      IF( N_CULVERTS.GT.0 ) THEN
        DO J = 1,N_CULVERTS
          CALL GET_CVT_SOURCES( J,AT,LT )
!          OJ = OBS_CVT(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_CVT(J)%GEO%BLOCKEL(I)
!              BLOCKAGE(IELEM) = OBS_CVT(J)%GEO%BLOCKAL(I)
!            ENDDO
!          ENDIF
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     AQUIRE INFO FROM LUOTS AND LUOHY
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_SOURCES
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_OBS_POLYGONS
!                    ********************************
!
     &( IFIC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: IFIC
      INTEGER I,J,NP, K0,K1,K2,K3,K4,K5, N1,N2
      DOUBLE PRECISION DIST
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FIRST PASS FOR MEMORY ALLOCATION
!
      OBS_GEO%NPOLY = 0
      OBS_GEO%NPOIN = 0
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=101) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' .OR.
     &    STRING(K1:K1).EQ.':' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSING OF NPOIN ONLY
!
!     STRIP SPACES
      K5 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K1:K5), ' ') + K1-1
!     STRIP TO THE END OF THE FIRST VALUE
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     _________________________________________________________________
!     READ A HEADER LINE AND THE REST OF THE POLYGON
!
      READ(STRING(K1:K2),*) NP
      OBS_GEO%NPOLY = OBS_GEO%NPOLY + 1
      OBS_GEO%NPOIN = OBS_GEO%NPOIN + NP
      DO I = 1,NP
        READ(IFIC,*)
      ENDDO
!
      GOTO 100
!     _________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 101  CONTINUE
      REWIND(IFIC)
!     _________________________________________________________________
!     ALLOCATING MEMORY
!
      ALLOCATE( OBS_GEO%N(OBS_GEO%NPOLY) )
      ALLOCATE( OBS_GEO%L(OBS_GEO%NPOLY) )
      OBS_GEO%L = -1
      ALLOCATE( OBS_GEO%P(OBS_GEO%NPOLY+1) )
      ALLOCATE( OBS_GEO%EPAI(OBS_GEO%NPOLY) )
      OBS_GEO%EPAI = 0.D0
!      ALLOCATE( OBS_GEO%EINF(OBS_GEO%NPOLY) )
!      OBS_GEO%EINF = 0.D0
      ALLOCATE( OBS_GEO%XPOLY(OBS_GEO%NPOIN) )
      ALLOCATE( OBS_GEO%YPOLY(OBS_GEO%NPOIN) )
      ALLOCATE( OBS_GEO%LPOLY(OBS_GEO%NPOIN) )
      OBS_GEO%LPOLY = 0.D0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SECOND PASS FOR RECORDING
!
      I = 0
      OBS_GEO%P(1) = 1
!
 200  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 200
      ELSEIF( STRING(K1:K1).EQ.'#' .OR.
     &    STRING(K1:K1).EQ.':' ) THEN
        GO TO 200
      ENDIF
!     _________________________________________________________________
!     PARSING OF ( NPOIN THICKNESS "NAME OF THE OBSTACLE" )
!
!     STRIP SPACES
      K5 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K1:K5), ' ') + K1-1
!     STRIP TO THE END OF THE FIRST VALUE
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE TO THE NEXT SPACE
      K3 =  VERIFY(STRING(K0:K5), ' ') + K0-1
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K3:K5), ' ') + K3-1
!     STRIP TO THE END OF THE FIRST VALUE
      K4 = VERIFY(STRING(K3:K0-1), ' ',BACK=.TRUE.) + K3-1
!     MOVE TO THE NEXT SPACE
      K0 = VERIFY(STRING(K0:K5), ' ') + K0-1
!     _________________________________________________________________
!     READ A HEADER LINE AND THE REST OF THE POLYGON
!
      I = I + 1
!
      READ(STRING(K1:K2),*) NP
      OBS_GEO%P(I+1) = OBS_GEO%P(I) + NP
      READ(STRING(K3:K4),*) OBS_GEO%EPAI(I)
      OBS_GEO%N(I)(1:) = STRING(K0+1:K5-1)
!
      N1 = OBS_GEO%P(I)
      N2 = OBS_GEO%P(I+1)-1
      DO J = N1,N2
        READ(IFIC,*) OBS_GEO%XPOLY(J),OBS_GEO%YPOLY(J)
      ENDDO
      DO J = N1+1,N2
        OBS_GEO%LPOLY(J) = OBS_GEO%LPOLY(J-1) + SQRT(
     &       ( OBS_GEO%XPOLY(J)-OBS_GEO%XPOLY(J-1) )**2 +
     &       ( OBS_GEO%YPOLY(J)-OBS_GEO%YPOLY(J-1) )**2 )
      ENDDO
      IF( ABS(OBS_GEO%XPOLY(N1)-OBS_GEO%XPOLY(N2)).LT.1.D-6 .AND.
     &    ABS(OBS_GEO%YPOLY(N1)-OBS_GEO%YPOLY(N2)).LT.1.D-6 ) THEN
        OBS_GEO%L = -2
      ENDIF
!
      GOTO 200
!     _________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 201  CONTINUE
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_OBS_POLYGONS
!
!======================================================================
!
!
!                    ********************************
                     SUBROUTINE READ_FIC_OBS_SETTINGS
!                    ********************************
!
     &( IFIC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: IFIC
!
      INTEGER I,J, K0,K1,K2,K3,K4, IERR
      INTEGER I_BRC,I_WEI,I_BDG,I_CLS,I_SLU,I_TBI,I_CVT
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      N_BREACHES = 0
      I_BRC = 0
      N_SLUICES = 0
      I_SLU = 0
      N_WEIRS = 0
      I_WEI = 0
      N_BRIDGES = 0
      I_BDG = 0
      N_CLOSURES = 0
      I_CLS = 0
      N_TURBINES = 0
      I_TBI = 0
      N_CULVERTS = 0
      I_CVT = 0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
      IERR = 0
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 =  MAX( INDEX(STRING(K1:K4), ':'),
     &           INDEX(STRING(K1:K4), '=') ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
      IF( STRING(K1:K1+30).EQ.'NUMBER OF OBSTACLES DEFINED AS' ) THEN
        IF( STRING(K1+31:K2).EQ.'BREACHES' ) THEN
          READ(STRING(K3:K4),*) N_BREACHES
          ALLOCATE( OBS_BRC(N_BREACHES) )
        ELSEIF( STRING(K1+31:K2).EQ.'SLUICES' ) THEN
          READ(STRING(K3:K4),*) N_SLUICES
          ALLOCATE( OBS_SLU(N_SLUICES) )
        ELSEIF( STRING(K1+31:K2).EQ.'WEIRS' ) THEN
          READ(STRING(K3:K4),*) N_WEIRS
          ALLOCATE( OBS_WEI(N_WEIRS) )
        ELSEIF( STRING(K1+31:K2).EQ.'BRIDGES' ) THEN
          READ(STRING(K3:K4),*) N_BRIDGES
          ALLOCATE( OBS_BDG(N_BRIDGES) )
        ELSEIF( STRING(K1+31:K2).EQ.'CLOSURES' ) THEN
          READ(STRING(K3:K4),*) N_CLOSURES
          ALLOCATE( OBS_CLS(N_CLOSURES) )
        ELSEIF( STRING(K1+31:K2).EQ.'TURBINES' ) THEN
          READ(STRING(K3:K4),*) N_TURBINES
          ALLOCATE( OBS_TBI(N_TURBINES) )
        ELSEIF( STRING(K1+31:K2).EQ.'CULVERTS' ) THEN
          READ(STRING(K3:K4),*) N_CULVERTS
          ALLOCATE( OBS_CVT(N_CULVERTS) )
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
          WRITE(LU,*) '    COULD NOT RECOGNISE THE TYPE OF THIS'
          WRITE(LU,*) '    OBSTACLE: ',STRING(K1:K2)
          CALL PLANTE(1)
          STOP
        ENDIF
!
!     _________________________________________________________________
!     READ NAME OF OBSTACLES AS THE START OF THE BLOCK
!
      ELSEIF( STRING(K1:K1+11).EQ.'NAME OF THE' ) THEN
!
        IF( STRING(K1+12:K2).EQ.'BREACH' ) THEN
          IF( N_BREACHES.EQ.0 .OR. I_BRC.GT.N_BREACHES ) GOTO 501
          I_BRC = I_BRC + 1
          OBS_BRC(I_BRC)%GEO%OID = 0
          OBS_BRC(I_BRC)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_BRC(I_BRC)%GEO%NAME ) THEN
              OBS_BRC(I_BRC)%GEO%OID = I
              OBS_BRC(I_BRC)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
              IF( OBS_GEO%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_BRC(I_BRC)%GEO%OID.EQ.0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BRC_SETTINGS(IFIC,I_BRC,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'SLUICE' ) THEN
          IF( N_SLUICES.EQ.0 .OR. I_SLU.GT.N_SLUICES ) GOTO 501
          I_SLU = I_SLU + 1
          OBS_SLU(I_SLU)%GEO%OID = 0
          OBS_SLU(I_SLU)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_SLU(I_SLU)%GEO%NAME ) THEN
              OBS_SLU(I_SLU)%GEO%OID = I
              OBS_SLU(I_SLU)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
              IF( OBS_GEO%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_SLU(I_SLU)%GEO%OID .EQ. 0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_SLU_SETTINGS(IFIC,I_SLU,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'WEIR' ) THEN
          IF( N_WEIRS.EQ.0 .OR. I_WEI.GT.N_WEIRS ) GOTO 501
          I_WEI = I_WEI + 1
          OBS_WEI(I_WEI)%GEO%OID = 0
          OBS_WEI(I_WEI)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_WEI(I_WEI)%GEO%NAME ) THEN
              OBS_WEI(I_WEI)%GEO%OID = I
              OBS_WEI(I_WEI)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
              IF( OBS_GEO%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_WEI(I_WEI)%GEO%OID .EQ. 0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_WEI_SETTINGS(IFIC,I_WEI,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'BRIDGE' ) THEN
          IF( N_BRIDGES.EQ.0 .OR. I_BDG.GT.N_BRIDGES ) GOTO 501
          I_BDG = I_BDG + 1
          OBS_BDG(I_BDG)%GEO%OID = 0
          OBS_BDG(I_BDG)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_BDG(I_BDG)%GEO%NAME ) THEN
              OBS_BDG(I_BDG)%GEO%OID = I
              OBS_BDG(I_BDG)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
              IF( OBS_GEO%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_BDG(I_BDG)%GEO%OID .EQ. 0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BDG_SETTINGS(IFIC,I_BDG,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'CLOSURE' ) THEN
          IF( N_CLOSURES.EQ.0 .OR. I_CLS.GT.N_CLOSURES ) GOTO 501
          I_CLS = I_CLS + 1
          OBS_CLS(I_CLS)%GEO%OID = 0
          OBS_CLS(I_CLS)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_CLS(I_CLS)%GEO%NAME ) THEN
              OBS_CLS(I_CLS)%GEO%OID = I
              OBS_CLS(I_CLS)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
            ENDIF
          ENDDO
          IF( OBS_CLS(I_CLS)%GEO%OID .EQ. 0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CLS_SETTINGS(IFIC,I_CLS,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'TURBINE' ) THEN
          IF( N_TURBINES.EQ.0 .OR. I_TBI.GT.N_TURBINES ) GOTO 501
          I_TBI = I_TBI + 1
          OBS_TBI(I_TBI)%GEO%OID = 0
          OBS_TBI(I_TBI)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_TBI(I_TBI)%GEO%NAME ) THEN
              OBS_TBI(I_TBI)%GEO%OID = I
              OBS_TBI(I_TBI)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
              IF( OBS_GEO%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_TBI(I_TBI)%GEO%OID .EQ. 0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_TBI_SETTINGS(IFIC,I_TBI,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'CULVERT' ) THEN
          IF( N_CULVERTS.EQ.0 .OR. I_TBI.GT.N_CULVERTS ) GOTO 501
          I_CVT = I_CVT + 1
          OBS_CVT(I_CVT)%GEO%OID = 0
          OBS_CVT(I_CVT)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_GEO%NPOLY
            IF( OBS_GEO%N(I).EQ.OBS_CVT(I_CVT)%GEO%NAME ) THEN
              OBS_CVT(I_CVT)%GEO%OID = I
              OBS_CVT(I_CVT)%GEO%EPAI = OBS_GEO%EPAI(I)
              OBS_GEO%L(I) = ABS(OBS_GEO%L(I))
              IF( OBS_GEO%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_CVT(I_CVT)%GEO%OID .EQ. 0 ) GOTO 502
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_TBI_SETTINGS(IFIC,I_TBI,IERR)
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
          WRITE(LU,*) '    COULD NOT RECOGNISE THE NAME OF THIS'
          WRITE(LU,*) '    OBSTACLE: ',STRING(K1:K2)
          CALL PLANTE(1)
          STOP
        ENDIF
      ELSE
        RETURN
      ENDIF
!
      IF( IERR.LT.0 ) THEN
        GOTO 201
      ENDIF
      GOTO 100
!
 501  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    DEFINITION OF AN OBSTACLE FOUND WITH'
      WRITE(LU,*) '    INSUFFICIENT NUMBERS SET FOR ',STRING(K1+12:K2)
      CALL PLANTE(1)
      STOP
 502  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    MISSING POLYGON FOR ',STRING(K3:K4)
      CALL PLANTE(1)
      STOP
 503  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    A CLOSED POLYGON CANNOT BE USED AS SUPPORT'
      WRITE(LU,*) '    TO AN OBSTACLE OF TYPE ',STRING(K1+12:K2)
      CALL PLANTE(1)
      STOP
!
!     _________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 201  CONTINUE
!     _________________________________________________________________
!     REMAINING CHECKS IN ONE BUNDLE ...
!
      IF( I_BRC.NE.N_BREACHES .OR.
     &    I_SLU.NE.N_SLUICES .OR.
     &    I_WEI.NE.N_WEIRS .OR.
     &    I_BDG.NE.N_BRIDGES .OR.
     &    I_CLS.NE.N_CLOSURES .OR.
     &    I_TBI.NE.N_TURBINES .OR.
     &    I_CVT.NE.N_CULVERTS ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
        WRITE(LU,*) '    NOT ENOUGH OBSTACLE FOUND FOR WHAT WAS'
        WRITE(LU,*) '    DECLARED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     RECONCILIATION OF IDS
!
!     _________________________________________________________________
!     FIRST PASS TO GET ALL POLYGON TO AN OBSTACLE
!
!      DO I = 1,OBS_GEO%NPOLY
!!
!        IF( N_BREACHES.GT.0 ) THEN
!          DO J = 1,N_BREACHES
!            IF( OBS_GEO%N(I).EQ.OBS_BRC(J)%GEO%NAME ) THEN
!              OBS_BRC(J)%GEO%OID = I
!              OBS_BRC(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!        IF( N_SLUICES.GT.0 ) THEN
!          DO J = 1,N_SLUICES
!            IF( OBS_GEO%N(I).EQ.OBS_SLU(J)%GEO%NAME ) THEN
!              OBS_SLU(J)%GEO%OID = I
!              OBS_SLU(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!        IF( N_WEIRS.GT.0 ) THEN
!          DO J = 1,N_WEIRS
!            IF( OBS_GEO%N(I).EQ.OBS_WEI(J)%GEO%NAME ) THEN
!              OBS_WEI(J)%GEO%OID = I
!              OBS_WEI(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_WEI(J)%GEO%WIDTH = OBS_WEI(J)%GEO%WIDTH
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!        IF( N_BRIDGES.GT.0 ) THEN
!          DO J = 1,N_BRIDGES
!            IF( OBS_GEO%N(I).EQ.OBS_BDG(J)%GEO%NAME ) THEN
!              OBS_BDG(J)%GEO%OID = I
!              OBS_BDG(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!        IF( N_CLOSURES.GT.0 ) THEN
!          DO J = 1,N_CLOSURES
!            IF( OBS_GEO%N(I).EQ.OBS_CLS(J)%GEO%NAME ) THEN
!              OBS_CLS(J)%GEO%OID = I
!              OBS_CLS(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!        IF( N_TURBINES.GT.0 ) THEN
!          DO J = 1,N_TURBINES
!            IF( OBS_GEO%N(I).EQ.OBS_TBI(J)%GEO%NAME ) THEN
!              OBS_TBI(J)%GEO%OID = I
!              OBS_TBI(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!        IF( N_CULVERTS.GT.0 ) THEN
!          DO J = 1,N_CULVERTS
!            IF( OBS_GEO%N(I).EQ.OBS_CVT(J)%GEO%NAME ) THEN
!              OBS_CVT(J)%GEO%OID = I
!              OBS_CVT(J)%GEO%EPAI = OBS_GEO%EPAI(I)
!              OBS_GEO%L(I) = .TRUE.
!            ENDIF
!          ENDDO
!        ENDIF
!!
!      ENDDO
!
!     _________________________________________________________________
!     SECOND PASS TO MAKE SURE EVERY OBSTACLE HAS A POLYGON
!
!      IF( N_BREACHES.GT.0 ) THEN
!        DO J = 1,N_BREACHES
!          IF( OBS_BRC(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON FOR ',OBS_BRC(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!!
!      IF( N_SLUICES.GT.0 ) THEN
!        DO J = 1,N_SLUICES
!          IF( OBS_SLU(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON DEFINED ',OBS_SLU(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!!
!      IF( N_WEIRS.GT.0 ) THEN
!        DO J = 1,N_WEIRS
!          IF( OBS_WEI(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON DEFINED ',OBS_WEI(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!!
!      IF( N_BRIDGES.GT.0 ) THEN
!        DO J = 1,N_BRIDGES
!          IF( OBS_BDG(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON DEFINED ',OBS_BDG(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!!
!      IF( N_CLOSURES.GT.0 ) THEN
!        DO J = 1,N_CLOSURES
!          IF( OBS_CLS(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON DEFINED ',OBS_CLS(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!!
!      IF( N_TURBINES.GT.0 ) THEN
!        DO J = 1,N_TURBINES
!          IF( OBS_TBI(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON DEFINED ',OBS_TBI(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!!
!      IF( N_CULVERTS.GT.0 ) THEN
!        DO J = 1,N_CULVERTS
!          IF( OBS_CVT(J)%GEO%OID.EQ.0 ) THEN
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    MISSING POLYGON DEFINED ',OBS_CVT(J)%GEO%NAME
!      CALL PLANTE(1)
!      STOP
!          ENDIF
!        ENDDO
!      ENDIF
!
!     _________________________________________________________________
!     THIRD PASS TO MAKE SURE EVERY POLYGON IS ASSOCIATED TO OBSTACLE
!
!      IF( OBS_GEO%NPOLY.GT.0 ) THEN
!        DO J = 1,OBS_GEO%NPOLY
!          IF( .NOT.OBS_GEO%L(J) ) THEN
!      WRITE(LU,*) '/!\ WARNING FROM SUBROUTINE READ_FIC_OBS_POLYGONS'
!      WRITE(LU,*) '    UNATTRIBUTED POLYGON: ',OBS_GEO%N(J)
!      WRITE(LU,*) ''
!          ENDIF
!        ENDDO
!      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_GEOMETRY
!                       ***************************
!
     &( X,Y,IKLE,SURFAC,XNEBOR,YNEBOR,NELEM,NELMAX,NPOIN,NPTFR )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: NELEM, NPOIN, NELMAX, NPTFR
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),
     &  SURFAC(NELEM),XNEBOR(NPTFR,2),YNEBOR(NPTFR,2)
!
      INTEGER J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     COMPUTES THE WIDTH OF AN OBSTACLE
!       AS THE AVERAGE OF THE PROJECTED DISTANCE FROM THE RIGHT AND
!       LEFT OF THE OBSTACLE ( WAVE NUMBER = 1 )
!
!      O%WIDTH = GET_OBS_WIDTH( O,1 )
!      WRITE(LU,*) 'LENGTH OF THE OBSTACLE ',O%NAME
!      WRITE(LU,*) '    => ',O%WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
          CALL SET_OBS_SIDESWAY( OBS_BRC(J)%GEO,
     &      X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
          CALL SET_OBS_BLOCKAGE( OBS_BRC(J)%GEO,NELEM )
          CALL SET_OBS_SURROUND( OBS_BRC(J)%GEO,
     &      X,Y,XNEBOR,YNEBOR,NELEM,NPOIN,NPTFR )
          CALL SET_OBS_COUPLING( OBS_BRC(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          CALL SET_OBS_SIDESWAY( OBS_SLU(J)%GEO,
     &      X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
          CALL SET_OBS_BLOCKAGE( OBS_SLU(J)%GEO,NELEM )
          CALL SET_OBS_SURROUND( OBS_SLU(J)%GEO,
     &      X,Y,XNEBOR,YNEBOR,NELEM,NPOIN,NPTFR )
          CALL SET_OBS_COUPLING( OBS_SLU(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          CALL SET_OBS_SIDESWAY( OBS_WEI(J)%GEO,
     &      X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
          CALL SET_OBS_BLOCKAGE( OBS_WEI(J)%GEO,NELEM )
          CALL SET_OBS_SURROUND( OBS_WEI(J)%GEO,
     &      X,Y,XNEBOR,YNEBOR,NELEM,NPOIN,NPTFR )
          CALL SET_OBS_COUPLING( OBS_WEI(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          CALL SET_OBS_SIDESWAY( OBS_BDG(J)%GEO,
     &      X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
          CALL SET_OBS_BLOCKAGE( OBS_BDG(J)%GEO,NELEM )
          CALL SET_OBS_SURROUND( OBS_BDG(J)%GEO,
     &      X,Y,XNEBOR,YNEBOR,NELEM,NPOIN,NPTFR )
          CALL SET_OBS_COUPLING( OBS_BDG(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_CLOSURES.GT.0 ) THEN
        DO J = 1,N_CLOSURES
!         POLYLINE
!!          IF( OBS_GEO%L(OBS_CLS(J)%GEO%OID).EQ.1 ) THEN
            CALL SET_OBS_SIDESWAY( OBS_CLS(J)%GEO,
     &        X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
            CALL SET_OBS_BLOCKAGE( OBS_CLS(J)%GEO,NELEM )
!           NO NEED FOR SURROUND SOUNDINGS OF A CLOSURE
!           NO NEED FOR COUPLING THROUGH A CLOSURE
!         POLYGONE
!!          ELSEIF( OBS_GEO%L(OBS_CLS(J)%GEO%OID).EQ.2 ) THEN
!!          ENDIF
        ENDDO
      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
        DO J = 1,N_TURBINES
          CALL SET_OBS_SIDESWAY( OBS_TBI(J)%GEO,
     &      X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
          CALL SET_OBS_BLOCKAGE( OBS_TBI(J)%GEO,NELEM )
          CALL SET_OBS_SURROUND( OBS_TBI(J)%GEO,
     &      X,Y,XNEBOR,YNEBOR,NELEM,NPOIN,NPTFR )
          CALL SET_OBS_COUPLING( OBS_TBI(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_CULVERTS.GT.0 ) THEN
        DO J = 1,N_CULVERTS
!          CALL SET_OBS_ALONGWAY( OBS_CVT(J)%GEO,
!     &                          X,Y,SURFAC,IKLE,NELEM,NELMAX,NPOIN )
!          CALL SET_OBS_COUPLING( OBS_CVT(J)%GEO )
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     AQUIRE INFO FROM LUOTS AND LUOHY
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_GEOMETRY
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_PROPERTY
!                       ***************************
!
     &( LUOTS,LUOHY )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(INOUT) :: LUOTS,LUOHY
!
      INTEGER J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     COMPUTES THE WIDTH OF AN OBSTACLE
!       AS THE AVERAGE OF THE PROJECTED DISTANCE FROM THE RIGHT AND
!       LEFT OF THE OBSTACLE ( WAVE NUMBER = 1 )
!
!      O%WIDTH = GET_OBS_WIDTH( O,1 )
!      WRITE(LU,*) 'LENGTH OF THE OBSTACLE ',O%NAME
!      WRITE(LU,*) '    => ',O%WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
          CALL SET_OBS_BLOCKEL( OBS_BRC(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          CALL SET_OBS_BLOCKEL( OBS_SLU(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          CALL SET_OBS_BLOCKEL( OBS_WEI(J)%GEO )
          CALL ALLOBS_VARIABLE( OBS_WEI(J)%GEO,OBS_WEI(J)%VAR )
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          CALL SET_OBS_BLOCKEL( OBS_BDG(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_CLOSURES.GT.0 ) THEN
        DO J = 1,N_CLOSURES
          CALL SET_OBS_BLOCKEL( OBS_CLS(J)%GEO )
          !WRITE(LU,*) J,OBS_CLS(J)%GEO%NELMSK,OBS_CLS(J)%GEO%NAME
          !WRITE(LU,*) OBS_CLS(J)%GEO%BLOCKEL
        ENDDO
      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
        DO J = 1,N_TURBINES
          CALL SET_OBS_BLOCKEL( OBS_TBI(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_CULVERTS.GT.0 ) THEN
        DO J = 1,N_CULVERTS
          CALL SET_OBS_BLOCKEL( OBS_CVT(J)%GEO )
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     AQUIRE INFO FROM LUOTS AND LUOHY
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_PROPERTY
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_OBS_BLOCKAGE
!                       ***************************
!
     &( BLOCKAGE,NELEM,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NELEM,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
      DOUBLE PRECISION, INTENT(INOUT) :: BLOCKAGE(NELEM)
!
      INTEGER J,I,IELEM,OJ
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     COMPUTES THE WIDTH OF AN OBSTACLE
!       AS THE AVERAGE OF THE PROJECTED DISTANCE FROM THE RIGHT AND
!       LEFT OF THE OBSTACLE ( WAVE NUMBER = 1 )
!
!      O%WIDTH = GET_OBS_WIDTH( O,1 )
!      WRITE(LU,*) 'LENGTH OF THE OBSTACLE ',O%NAME
!      WRITE(LU,*) '    => ',O%WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
          CALL GET_BRC_BLOCKAGE( J,AT,LT )
          OJ = OBS_BRC(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_BRC(J)%GEO%BLOCKEL(I)
              BLOCKAGE(IELEM) = OBS_BRC(J)%GEO%BLOCKAL(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          CALL GET_SLU_BLOCKAGE( J,AT,LT )
          OJ = OBS_SLU(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_SLU(J)%GEO%BLOCKEL(I)
              BLOCKAGE(IELEM) = OBS_SLU(J)%GEO%BLOCKAL(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          CALL GET_WEI_BLOCKAGE( J,AT,LT )
          OJ = OBS_WEI(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_WEI(J)%GEO%BLOCKEL(I)
              BLOCKAGE(IELEM) = OBS_WEI(J)%GEO%BLOCKAL(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          CALL GET_BDG_BLOCKAGE( J,AT,LT )
          OJ = OBS_BDG(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_BDG(J)%GEO%BLOCKEL(I)
              BLOCKAGE(IELEM) = OBS_BDG(J)%GEO%BLOCKAL(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_CLOSURES.GT.0 ) THEN
        DO J = 1,N_CLOSURES
          CALL GET_CLS_BLOCKAGE( J,AT,LT )
          OJ = OBS_CLS(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_CLS(J)%GEO%BLOCKEL(I)
              BLOCKAGE(IELEM) = OBS_CLS(J)%GEO%BLOCKAL(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
        DO J = 1,N_TURBINES
          CALL GET_TBI_BLOCKAGE( J,AT,LT )
          OJ = OBS_TBI(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_TBI(J)%GEO%BLOCKEL(I)
              BLOCKAGE(IELEM) = OBS_TBI(J)%GEO%BLOCKAL(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
!      IF( N_CULVERTS.GT.0 ) THEN
!        DO J = 1,N_CULVERTS
!          CALL GET_CVT_BLOCKAGE( J,AT,LT )
!          OJ = OBS_CVT(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_CVT(J)%GEO%BLOCKEL(I)
!              BLOCKAGE(IELEM) = OBS_CVT(J)%GEO%BLOCKAL(I)
!            ENDDO
!          ENDIF
!        ENDDO
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     AQUIRE INFO FROM LUOTS AND LUOHY
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_BLOCKAGE
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_COUPLING
!                       ***************************
!
     &( O )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    SETTING PAIRS OF UPSTREAM AND DOWNSTREAM NODES ACCORDING
!+        TO THE PROJECTED DISTANCE OF THE NODES ALONG THE OBSTACLE
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
!
      INTEGER I,J,K, NT,NG, WAVE
      DOUBLE PRECISION DET,DIST,DJST, SUMW
!
!----------------------------------------------------------------------
!
      NT = O%IPIDS(O%NIPIDS) - 1
      ALLOCATE( O%ROOTS(NT) )
      DO I = 1,NT
        O%ROOTS(I) = 0
      ENDDO
!     _________________________________________________________________
!     COUNTING FOR MEMORY ALLOCATION
      DO I = 1,NT
        IF( O%WAVES(I).EQ.0 ) CYCLE
!
        DIST = HUGE(1.D0)
        WAVE = O%WAVES(I)
!
!       FIRST, SEARCH THE TARGETTED DISTANCE FOR NODE I
        DO J = 1,NT
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DIST = MIN( DIST,ABS(O%DPOLY(I)-O%DPOLY(J)) )
          ENDIF
        ENDDO
!
!       THEN, COUNT PAIRS
        DO J = 1,NT
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DET = ABS(O%DPOLY(I)-O%DPOLY(J))
            IF( ABS(DET-DIST).LT.1.D-6 ) THEN
!
              IF( I.LT.J ) THEN
!               PAIR I -> J
                O%ROOTS(I) = O%ROOTS(I) + 1
!               PAIR J -> I
                O%ROOTS(J) = O%ROOTS(J) + 1
              ELSE
!               PAIR J -> I ?
                DJST = HUGE(1.D0)
                DO K = 1,NT
                  IF( O%WAVES(J)+O%WAVES(K).EQ.0 ) THEN
                    DJST = MIN( DJST,ABS(O%DPOLY(J)-O%DPOLY(K)) )
                  ENDIF
                ENDDO
                IF( DJST.LT.DIST ) THEN
!                 PAIR I -> J
                  O%ROOTS(I) = O%ROOTS(I) + 1
!                 PAIR J -> I
                  O%ROOTS(J) = O%ROOTS(J) + 1
                ENDIF
              ENDIF
!
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!     _________________________________________________________________
!     MEMORY ALLOCATION
      O%NPAIRS = 0
      DO I = 1,NT
        IF( O%WAVES(I).GT.0 ) O%NPAIRS = O%NPAIRS + O%ROOTS(I)
      ENDDO
      ALLOCATE( O%PAIRS(O%NPAIRS) )
!     RELAXATION
      DO I = 1,O%NPAIRS
        O%PAIRS(I)%DIMR = O%NLAX
        ALLOCATE(O%PAIRS(I)%Q(O%PAIRS(I)%DIMR))
        O%PAIRS(I)%Q = 0.D0
      ENDDO
      O%NPAIRS = 0
!     _________________________________________________________________
!     MAKING FRIENDS
      DO I = 1,NT
        IF( ABS(O%WAVES(I)).EQ.0 ) CYCLE
!
        DIST = HUGE(1.D0)
        WAVE = O%WAVES(I)
!
!       FIRST, SEARCH THE TARGETTED DISTANCE FOR NODE I
        DO J = 1,NT
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DIST = MIN( DIST,ABS(O%DPOLY(I)-O%DPOLY(J)) )
          ENDIF
        ENDDO
!
!       THEN, COUNT PAIRS
        DO J = 1,NT
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DET = ABS(O%DPOLY(I)-O%DPOLY(J))
            IF( ABS(DET-DIST).LT.1.D-6 ) THEN
!
              IF( I.LT.J ) THEN
!               PAIR I <-> J
                O%NPAIRS = O%NPAIRS + 1
                IF( WAVE.GT.0 ) THEN
                  O%PAIRS(O%NPAIRS)%PU = I
                  O%PAIRS(O%NPAIRS)%PD = J
                ELSE
                  O%PAIRS(O%NPAIRS)%PU = J
                  O%PAIRS(O%NPAIRS)%PD = I
                ENDIF
                O%PAIRS(O%NPAIRS)%WAVE = ABS(WAVE)
              ELSE
!               PAIR J -> I ?
                DJST = HUGE(1.D0)
                DO K = 1,NT
                  IF( O%WAVES(J)+O%WAVES(K).EQ.0 ) THEN
                    DJST = MIN( DJST,ABS(O%DPOLY(J)-O%DPOLY(K)) )
                  ENDIF
                ENDDO
                IF( DJST.LT.DIST ) THEN
!                 PAIR I <-> J
                  O%NPAIRS = O%NPAIRS + 1
                  IF( WAVE.GT.0 ) THEN
                    O%PAIRS(O%NPAIRS)%PU = I
                    O%PAIRS(O%NPAIRS)%PD = J
                  ELSE
                    O%PAIRS(O%NPAIRS)%PU = J
                    O%PAIRS(O%NPAIRS)%PD = I
                  ENDIF
                  O%PAIRS(O%NPAIRS)%WAVE = ABS(WAVE)
                ENDIF
              ENDIF
!
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!
!     _________________________________________________________________
!     CORRECTION WIDTH
!
      IF( O%WIDTH.GT.0.D0 ) THEN
!
        SUMW = 0.D0
        DO I = 1,O%NPAIRS
          J = O%PAIRS(I)%PU
          K = O%PAIRS(I)%PD
          IF( O%WAVES(J).EQ.1 ) THEN
            SUMW = SUMW +
     &        ( O%WIDTHS(J)/O%ROOTS(J) + O%WIDTHS(K)/O%ROOTS(K) )
          ENDIF
        ENDDO
        SUMW = O%WIDTH / SUMW
!
        DO I = 1,O%NPAIRS
          J = O%PAIRS(I)%PU
          K = O%PAIRS(I)%PD
          IF( O%WAVES(J).EQ.1 ) THEN
            O%PAIRS(I)%WIDTH = SUMW *
     &        ( O%WIDTHS(J)/O%ROOTS(J) + O%WIDTHS(K)/O%ROOTS(K) )
          ENDIF
        ENDDO
!
      ENDIF
!
!     _________________________________________________________________
!     PRINTING
!      DO I = 1,O%NPAIRS
!        J = O%PAIRS(I)%PU
!        K = O%PAIRS(I)%PD
!        IF( O%WAVES(J).EQ.1 ) THEN
!          WRITE(LU,*) 2,O%WAVES(J)
!          WRITE(LU,*) O%XPOIN(J),O%YPOIN(J)
!          WRITE(LU,*) O%XPOIN(K),O%YPOIN(K)
!        ENDIF
!      ENDDO
!      CALL PLANTE(1)
!      STOP
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_COUPLING
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_CORNERED
!                       ***************************
!
     &( O )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    FOR EACH TIP OF THE PAIRS, FIND SURROUNDING NODES WITHIN
!+          A CORNER CENTERRED ON THE SOURCE-XY DIRECTION
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
!
      INTEGER I,J,K, WAVE
      DOUBLE PRECISION SUMA,DIST,SOX,SOY,ALPHA,GAMMA, XI,YI,XJ,YJ
!
!----------------------------------------------------------------------
!
!     _________________________________________________________________
!     PAIR'S CHARACTERISTICS
!      DO I = 1,O%NPAIRS
!        IF( O%WAVES(I).EQ.0 ) CYCLE
!        SUMASU = 0.D0
!        SUMASD = 0.D0
!        DIST = HUGE(1.D0)
!        XI = O%XPOIN(I)
!        YI = O%YPOIN(I)
!        DO J = 1,O%PAIRS(I)%DIMP
!          SUMA = SUMA + O%SURFAC(O%PAIRS(I)%P(J))
!          XJ = O%XPOIN(O%PAIRS(I)%P(J))
!          YJ = O%YPOIN(O%PAIRS(I)%P(J))
!          DIST = MIN( DIST,(XI-XJ)*(XI-XJ)+(YI-YJ)*(YI-YJ) )
!          !WRITE(LU,*) XJ,YJ,O%SURFAC(O%PAIRS(I)%P(J))
!        ENDDO
!        !WRITE(LU,*) XjJYJ,SUMA,O%SURFAC(O%PAIRS(I)%P(J))
!        O%PAIRS(I)%SUMA = SUMA
!        O%PAIRS(I)%MINL = SQRT( DIST )
!        O%PAIRS(I)%DIMS = 0
!      ENDDO
!      !CALL PLANTE(1)
!      !STOP
!!     _________________________________________________________________
!!     COUNTING FOR MEMORY ALLOCATION
!      DO I = 1,O%NPAIRS
!        IF( O%WAVES(I).EQ.0 ) CYCLE
!!
!        WAVE = O%WAVES(I)
!        XI = O%XPOIN(I)
!        YI = O%YPOIN(I)
!!
!!       THIS DEFINES THE CONE OF VISION PI/8
!        SOX = O%SOURCX(I)
!        SOY = O%SOURCY(I)
!        ALPHA = 1.D0/SQRT(3.D0)  ! 2.PI/3.
!!
!!       NODES WITHIN SECTOR DEFINED BY SOURCE-XY AND ANGLE
!        DO J = 1,O%NPAIRS
!          IF( (O%WAVES(J)*WAVE).GT.0 .AND.
!     &        ABS(O%WAVES(J)).GT.ABS(WAVE)     ) THEN
!            XJ = O%XPOIN(J)-O%XPOIN(I)
!            YJ = O%YPOIN(J)-O%YPOIN(I)
!            GAMMA = ( SOX*YJ-XJ*SOY )/( SOX*XJ+SOY*YJ )
!            DIST = SQRT( XJ*XJ+YJ*YJ )
!            IF( ABS(GAMMA).LE.ALPHA .AND.
!     &          DIST.LT.1.5D0*O%PAIRS(I)%MINL ) THEN
!              O%PAIRS(I)%DIMS = O%PAIRS(I)%DIMS + 1
!            ENDIF
!          ENDIF
!        ENDDO
!!
!      ENDDO
!!     _________________________________________________________________
!!     MEMORY ALLOCATION
!      DO I = 1,O%NPAIRS
!        IF( O%PAIRS(I)%DIMS.GT.0 ) THEN
!          ALLOCATE(O%PAIRS(I)%S(O%PAIRS(I)%DIMS))
!        ENDIF
!      ENDDO
!!     _________________________________________________________________
!!     MAKING FRIENDS
!      DO I = 1,O%NPAIRS
!        IF( O%PAIRS(I)%DIMS.EQ.0 ) CYCLE
!!
!        WAVE = O%WAVES(I)
!        XI = O%XPOIN(I)
!        YI = O%YPOIN(I)
!        O%PAIRS(I)%DIMS = 0
!!
!!       THIS DEFINES THE CONE OF VISION PI/8
!        SOX = O%SOURCX(I)
!        SOY = O%SOURCY(I)
!        ALPHA = 1.D0/SQRT(3.D0)
!!
!!       NODES WITHIN SECTOR DEFINED BY SOURCE-XY AND ANGLE
!        DO J = 1,O%NPAIRS
!          IF( (O%WAVES(J)*WAVE).GT.0 .AND.
!     &        ABS(O%WAVES(J)).GT.ABS(WAVE)     ) THEN
!            XJ = O%XPOIN(J)-O%XPOIN(I)
!            YJ = O%YPOIN(J)-O%YPOIN(I)
!            GAMMA = ( SOX*YJ-XJ*SOY )/( SOX*XJ+SOY*YJ )
!            DIST = SQRT( XJ*XJ+YJ*YJ )
!            IF( ABS(GAMMA).LE.ALPHA .AND.
!     &          DIST.LT.1.5D0*O%PAIRS(I)%MINL ) THEN
!              O%PAIRS(I)%DIMS = O%PAIRS(I)%DIMS + 1
!              O%PAIRS(I)%S(O%PAIRS(I)%DIMS) = J
!            ENDIF
!          ENDIF
!        ENDDO
!!
!      ENDDO
!!     _________________________________________________________________
!!     PRINTING
!!      DO I = 1,O%NPAIRS
!!        IF( O%WAVES(I).EQ.1 ) THEN
!!          DO J = 1,O%PAIRS(I)%DIMS
!!      WRITE(LU,*) 2,O%WAVES(I)
!!      WRITE(LU,*) O%XPOIN(I),O%YPOIN(I)
!!      WRITE(LU,*) O%XPOIN(O%PAIRS(I)%S(J)),O%YPOIN(O%PAIRS(I)%S(J))
!!          ENDDO
!!        ENDIF
!!      ENDDO
!!      DO I = 1,O%NPAIRS
!!        IF( O%WAVES(I).EQ.-1 ) THEN
!!          DO J = 1,O%PAIRS(I)%DIMS
!!      WRITE(LU,*) 2,O%WAVES(I)
!!      WRITE(LU,*) O%XPOIN(I),O%YPOIN(I)
!!      WRITE(LU,*) O%XPOIN(O%PAIRS(I)%S(J)),O%YPOIN(O%PAIRS(I)%S(J))
!!          ENDDO
!!        ENDIF
!!      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_CORNERED
!
!======================================================================
!
!                        **************************
                         SUBROUTINE SET_OBS_BLOCKEL
!                        **************************
!
     &( O )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
!
      INTEGER I, N1,N2, NE, IP
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     OBS_BRC(J)%GEO%OMSK:
!     1: MASKEL IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     2: POROS IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     3: MASKEL IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!     4: POROS IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     COUNTING FOR MEMORY ALLOCATION
!
      IP = MAX( 1,IPID+1 )
      N1 = O%IPMSK(IP)
      N2 = O%IPMSK(IP+1)-1
      NE = 0
      !WRITE(LU,*) IP,N1,N2,O%IPMSK
      !WRITE(LU,*) O%SIMSK
      !CALL PLANTE(1)
      !STOP
!
!     CASE WHERE THE MASKING IS FOCUSED ON THE POLYGONS
      IF( O%OMSK.EQ.1 .OR. O%OMSK.EQ.2 ) THEN
        DO I = N1,N2
          IF( O%SIMSK(I).EQ.O%OID ) THEN
            NE = NE + 1
          ENDIF
        ENDDO
!     CASE WHERE THE MASKING IS SPREAD WITHIN THE EPAI-ZONE
!      ELSEIF( O%OMSK.EQ.3 .OR. O%OMSK.EQ.4 ) THEN
!        DO I = N1,N2
!          IF( ABS(O%SIMSK(I)).EQ.O%OID ) THEN
!            NE = NE + 1
!          ENDIF
!        ENDDO
      ENDIF
!     _________________________________________________________________
!     MEMORY ALLOCATION
!
      O%NELMSK = NE
      !WRITE(LU,*) NE
      ALLOCATE( O%BLOCKEL(NE) )
      ALLOCATE( O%BLOCKAL(NE) )
      NE = 0
!     _________________________________________________________________
!     FILL-IN THE BLANKS
!
!     CASE WHERE THE MASKING IS FOCUSED ON THE POLYGONS
      IF( O%OMSK.EQ.1 .OR. O%OMSK.EQ.2 ) THEN
        DO I = N1,N2
          IF( O%SIMSK(I).EQ.O%OID ) THEN
            NE = NE + 1
            O%BLOCKEL(NE) = O%IEMSK(I)
          ENDIF
        ENDDO
!     CASE WHERE THE MASKING IS SPREAD WITHIN THE EPAI-ZONE
!      ELSEIF( O%OMSK.EQ.3 .OR. O%OMSK.EQ.4 ) THEN
!        DO I = N1,N2
!          IF( ABS(O%SIMSK(I)).EQ.O%OID ) THEN
!            NE = NE + 1
!            O%BLOCKEL(NE) = O%IEMSK(I)
!          ENDIF
!        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_BLOCKEL
!
!======================================================================
!
!                   ******************************
                    SUBROUTINE WRT_OBS_INFORMATION
!                   ******************************
!
     &( )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I, NE,NT
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      NT = OBS_GEO%IPIDS(OBS_GEO%NIPIDS) - 1
!      NE = OBS_GEO%IPMSK(OBS_GEO%NIPIDS) - 1
!!
!      RETURN
!!
!      WRITE(LU,*) '##############'
!      WRITE(LU,*) NT
!      DO I = 1,NT
!         WRITE(LU,*) OBS_GEO%XPOIN(I),OBS_GEO%YPOIN(I),OBS_GEO%WAVES(I)
!      ENDDO
!      WRITE(LU,*) '##############'
!
!      WRITE(LU,*) '##############'
!      WRITE(LU,*) NE
!      DO I = 1,NE
!         WRITE(LU,*) OBS_GEO%SIMSK(I),OBS_GEO%IEMSK(I)
!      ENDDO
!      WRITE(LU,*) '##############'
!!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE WRT_OBS_INFORMATION
!
!======================================================================
!
      END MODULE OBSTACLES
