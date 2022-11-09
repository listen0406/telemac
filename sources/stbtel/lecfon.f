!                       *****************
                        SUBROUTINE LECFON
!                       *****************
!
     &( XRELV , YRELV , ZRELV , NBAT , NFOND , NBFOND ,  NP ,
     &  NPT , FONTRI , CORTRI , MAILLE, NGEO )
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Parsing bathymetric files
!
!history  J.C. GALLAND (LNH)
!+        25/03/92
!+        V5P2
!+   Creation of the subroutine.
!
!history  P. LANG (SOGREAH)
!+        09/11/94
!+        V5P2
!+   Modifications TRIGRID.
!
!history  P. CHAILLET (LNH)
!+        01/07/96
!+        V5P2
!+   Modifications FASTTABS
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|  XRELV,YRELV | -->|  BATHYMETRIC COORDINATES
!|  ZRELV       | -->|  BATHYMETRIC VALUES
!|  NBAT        | -->|  NUMBER OF BATHYMETRIC VALUES
!|  NFOND       | -->|  LOGICAL UNITS OF THE BATHYMETRIC FILES
!|  NBFOND      | -->|  NUMBER OF BATHYMETRIC FILES (5 MAXI)
!|  FOND        | -->|  NAMES OF THE BATHYMETRIC FILES
!|  NP          | -->|  NUMBER OF BATHYMETRIC VALUES READ BY LECFON
!|  NPT         | -->|  TOTAL NUMBER OF BATHYMETRIC VALUES
!|  FONTRI      | -->|  FILE POINTER TO THE TRIGRID BATHYEMTRIC VALUES
!|  CORTRI      | -->|  CORRECTIVE VALUES FOR TRIGRID BATHYMETRIC VALUES
!|  MAILLE      | -->|  NAME OF THE MESH GENERATOR
!|  NRES        | -->|  INDEX FOR THE GEOMETRIE FILE
!|  NGEO        | -->|  INDEX FOR THE UNIVERSAL FILE
!|  NLIM        | -->|  INDEX FOR THE DYNAM FILE
!|  NFO1        | -->|  INDEX FOR THE TRIGRID TRIANGL FILE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      DOUBLE PRECISION, INTENT(INOUT) :: XRELV(*) , YRELV(*) , ZRELV(*)
      INTEGER, INTENT(IN) :: NFOND(*) , NBAT , NBFOND
      INTEGER, INTENT(INOUT) :: NP(5), NPT
      LOGICAL, INTENT(IN) :: FONTRI
      DOUBLE PRECISION, INTENT(IN) :: CORTRI
      CHARACTER(LEN=9), INTENT(IN) ::  MAILLE
      INTEGER, INTENT(IN) :: NGEO
!
      INTEGER I
      INTEGER IDUMMY , ITRI
!
!     SIMGLE PRECISION (USE TO LOAD SINUSX FILE DATA)
!
      REAL   XSP , YSP , ZSP
!
      CHARACTER(LEN=1)  C
!
      CHARACTER(LEN=80) LIGNE
!
!
      INTRINSIC DBLE
!
!=======================================================================
!     INITIALISATION
!=======================================================================
!
      DO I=1,NBAT
        XRELV(I)=0.D0
        YRELV(I)=0.D0
        ZRELV(I)=0.D0
      ENDDO
!
!=======================================================================
!     PARSING BATHYMETRIC FILES
!=======================================================================
!
      NP(1) = 0
      NP(2) = 0
      NP(3) = 0
      NP(4) = 0
      NP(5) = 0
      NPT   = 0
!
!     IN CASE OF TRIGRID, IF FONTRI=TRUE BATHY IS READ DIRECTLY FROM
!     THE UNIVERSAL FILE, OTHERWISE COMMON PROCESSING APPLIES.
!
      IF (FONTRI) THEN
        IF (MAILLE.EQ.'TRIGRID') THEN
          WRITE (LU,4040)
          REWIND (NGEO)
          READ (NGEO,'(//)')
1         CONTINUE
            READ (NGEO,*,END=9000,ERR=9000) IDUMMY,XSP,YSP,ITRI,ZSP
            NPT = NPT + 1
            XRELV(NPT) = DBLE(XSP)
            YRELV(NPT) = DBLE(YSP)
            ZRELV(NPT) = DBLE(-ZSP) + CORTRI
            GOTO 1
9000      CONTINUE
          NP(1) = NPT
          WRITE (LU,4050) NPT
        ELSEIF (MAILLE.EQ.'FASTTABS') THEN
!
          WRITE (LU,4070)
          REWIND (NGEO)
2         CONTINUE
            READ (NGEO,'(A)',END=9010,ERR=8000) LIGNE
            IF (LIGNE(1:3).EQ.'GNN') THEN
              READ(LIGNE(4:80),*,ERR=8000,END=8000) IDUMMY,XSP,YSP,ZSP
              NPT = NPT + 1
              XRELV(NPT) = DBLE(XSP)
              YRELV(NPT) = DBLE(YSP)
              ZRELV(NPT) = DBLE(ZSP)
            ENDIF
            GOTO 2
9010      CONTINUE
        ENDIF
!
      ELSE
!
        DO I = 1,NBFOND
!
          REWIND NFOND(I)
30        READ(NFOND(I),1000,END=40) C
          IF (C(1:1).NE.'C'.AND.C(1:1).NE.'B') THEN
            BACKSPACE ( UNIT = NFOND(I) )
            NP(I)=NP(I)+1
            NPT  =NPT +1
            IF (NPT.GT.NBAT) THEN
              WRITE(LU,4020) NBAT
              CALL PLANTE(1)
              STOP
            ENDIF
!
!     PARSING THE SINUSX SINGLE PRECISION THEN -> DOUBLE PRECISION
!
            READ (NFOND(I),*) XSP,YSP,ZSP
            XRELV(NPT) = DBLE(XSP)
            YRELV(NPT) = DBLE(YSP)
            ZRELV(NPT) = DBLE(ZSP)
!
          ENDIF
          GOTO 30
40        CONTINUE
          IF (NP(I).EQ.0) THEN
            WRITE(LU,4030) I
            CALL PLANTE(1)
            STOP
          ENDIF
!
        ENDDO! I
      ENDIF
!
!
      RETURN
 8000 CONTINUE
      WRITE (LU,4001)
 4001 FORMAT (//,1X,'****************************'
     &        ,/,1X,'SUBROUTINE LECFON:'
     &        ,/,1X,'ERROR READING FASTTABS FILE.'
     &        ,/,1X,'****************************')
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
1000  FORMAT(A1)
4020  FORMAT(/,'****************************************************',/,
     &         'THE NUMBER OF BATHYMETRIC POINTS IS     ',/,
     &         'GREATER THAN:',                                  1I6,/,
     &         'CHANGE THE FOLLOWING PARAMETER ',/,
     &         'IN THE STEERING FILE: ',/,
     &         'MAXIMUM NUMBER OF BATHYMETRIC POINTS '             ,/,
     &         '****************************************************')
4030  FORMAT(/,'******************************************',/,
     &         'THE BOTTOM TOPOGRAPHY FILE ',I1,' IS EMPTY|',/,
     &         '******************************************',/)
4040  FORMAT(/,'****************************************',/,
     &         'SUBROUTINE LECFON',/,
     &         'READING BATHYMETRY IN TRIGRID MESH FILE',/
     &         '****************************************',/)
4050  FORMAT(/,'****************************************',/,
     &         'SUBROUTINE LECFON',/,
     &         'NUMBER OF BATHYMETRIC POINTS IN TRIGRID FILE : ',
     &         I5,/
     &         '****************************************',/)
4070  FORMAT(/,'****************************************',/,
     &         'SUBROUTINE LECFON',/,
     &         'NUMBER OF BATHYMETRIC POINTS IN FASTTABS FILE: ',
     &         I5,/
     &         '****************************************',/)
!
      END SUBROUTINE
