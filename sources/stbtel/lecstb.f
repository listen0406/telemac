!                       *****************
                        SUBROUTINE LECSTB
!                       *****************
!
     &( X , Y ,IKLE , NCOLOR , TITRE , NPOIN1 ,
     &  NGEO , NSEC2,NSEC3,NSEC11,NSEC12)
!
!***********************************************************************
!   STBTEL V5P2
!***********************************************************************
!
!brief    Parsing geometry file created by the SUPERTAB mesh generator
!
!history  J-C GALLAND (LNH)
!+        09/08/89
!+        V5P2
!+   Creation of the subroutine.
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y       |-->| MESH COORDINATES
!| IKLE      |<->| CONNECTIVITY
!| NCOLOR    |<--| ARRAY OF NODE COLOURS
!| TITRE     |<->| TITLE OF THE STUDY
!| TRAV1,2   |<->| WORKING ARRAYS
!| MESH      |<--| MESH
!| NDP       |-->| NUMBER OF NODES PER ELEMENT
!| NPOIN     |<--| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM     |<--| TOTAL NUMBER OF ELEMENT IN THE MESH
!| NPMAX     |-->| ACTUAL SIZE OF THE NODE-BASED X AND Y ARRAYS
!|           |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX    |-->| ACTUAL SIZE OF THE ELEMENT6BASED ARRAYS
!|           |   | (NELMAX = NELEM + 0.2*NELEM)
!| NRES      |-->| INDEX REFERING TO THE SERAFIN FILE
!| NGEO      |-->| INDEX REFERING TO THE MESH GENERATOR FILE
!| NLIM      |-->| INDEX REFERING TO THE DYNAM FILE
!| NFO1      |-->| INDEX REFERING TO THE TRIANGLE TRIGRID FILE
!| NSEC11    |-->| FILE POINTER TO NODES (SINGLE PRECISION)
!| NSEC12    |-->| FILE POINTER TO NODES (DOUBLE PRECISION)
!| NSEC2     |-->| FILE POINTER TO ELEMENTS
!| NSEC3     |-->| FILE POINTERS TO THE TITLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NPOIN,NELMAX
      IMPLICIT NONE
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(*) , Y(*)
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,4) , NCOLOR(*)
      CHARACTER(LEN=80), INTENT(INOUT) :: TITRE
      INTEGER, INTENT(IN) :: NPOIN1
      INTEGER, INTENT(IN) :: NGEO
      INTEGER, INTENT(IN) :: NSEC11 , NSEC12 , NSEC2 , NSEC3
!
      INTEGER INDIC3 , NSEC , N1 , N2 ,NCOLOI
      INTEGER INDIC1 , INDIC2 , I
!
      DOUBLE PRECISION X2 , Y2
      REAL X1 , Y1
!
      CHARACTER(LEN=2)  MOINS1
      CHARACTER(LEN=4)  BLANC
!
      INTRINSIC DBLE
!
!=======================================================================
!     INITIALISATION
!=======================================================================
!
      INDIC1 = 0
      INDIC2 = 0
      INDIC3 = 0
      REWIND NGEO
!
      DO I=1,NPOIN
        X(I) = 9999999.D0
        Y(I) = 9999999.D0
        NCOLOR(I) = 99999
      ENDDO
!
!=======================================================================
!     SEQUENTIAL PARSING IN PARTICULAR INDICES NSEC1, NSEC2 AND NSEC3
!=======================================================================
!
 10   READ(NGEO,1000,ERR=110,END=120) BLANC,MOINS1
      IF (MOINS1.NE.'-1'.OR.BLANC.NE.'    ') GOTO 10
 1000 FORMAT(A4,A2)
!
 20   READ(NGEO,2000,ERR=110,END=120) NSEC
      IF (NSEC.EQ.-1) THEN
        GOTO 20
!
!=======================================================================
!     PARSING OF THE TITLE
!=======================================================================
!
      ELSE IF (NSEC.EQ.NSEC3) THEN
        INDIC3 = 1
        READ(NGEO,25,ERR=110,END=120) TITRE
 25     FORMAT(A80)
!
!=======================================================================
!     PARSING OF THE COORDINATES AND OF NODE COLOURS
!=======================================================================
!
!     PARSING IN SINGLE PRECISION
!
      ELSE IF (NSEC.EQ.NSEC11) THEN
        INDIC1 = 1
!
        DO I=1,NPOIN1
          READ(NGEO,35,ERR=110,END=120) NSEC,N1,N2,NCOLOI,X1,Y1
!
!     PARSING IN DOUBLE PRECISION
!
          X(NSEC) = DBLE(X1)
          Y(NSEC) = DBLE(Y1)
          NCOLOR(NSEC) = NCOLOI
        ENDDO
!
 35     FORMAT(4I10,2E13.5)
!
        GOTO 50
!
!     PARSING DOUBLE PRECISION
!
      ELSE IF (NSEC.EQ.NSEC12) THEN
        INDIC1 = 1
!
        DO I=1,NPOIN1
          READ(NGEO,36,ERR=110,END=120) NSEC,N1,N2,NCOLOI
          READ(NGEO,37,ERR=110,END=120) X2,Y2
          X(NSEC) = X2
          Y(NSEC) = Y2
          NCOLOR(NSEC) = NCOLOI
        ENDDO
!
 36     FORMAT(4I10)
 37     FORMAT(2D25.16)
!
        GOTO 50
!
!=======================================================================
!       PARSING OF THE IKLE
!=======================================================================
!
      ELSE IF (NSEC.EQ.NSEC2) THEN
        INDIC2 = 1
        DO I=1,NELEM
          IF (MESH.EQ.2) THEN
            READ(NGEO,2000,ERR=110,END=120) NSEC
            READ(NGEO,4000,ERR=110,END=120) IKLE(I,1),IKLE(I,2),
     &                                       IKLE(I,3),IKLE(I,4)
          ELSE IF (MESH.EQ.3) THEN
            READ(NGEO,2000,ERR=110,END=120) NSEC
            READ(NGEO,4000,ERR=110,END=120) IKLE(I,1),IKLE(I,2),
     &                                       IKLE(I,3)
          ELSE
            WRITE(LU,4400) MESH
 4400       FORMAT(2X,'TYPE OF MESH NOT AVAILABLE : MESH = ',I3)
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDDO
        GOTO 50
!
      ENDIF
!
 50   IF (INDIC1.EQ.1.AND.INDIC2.EQ.1.AND.INDIC3.EQ.1) THEN
        GOTO 60
      ELSE
        GOTO 10
      ENDIF
!
 110  CONTINUE
      WRITE(LU,4100)
      CALL PLANTE(1)
      STOP
 120  CONTINUE
      WRITE(LU,4200)
      CALL PLANTE(1)
      STOP
!
 60   CONTINUE
!
 2000 FORMAT(I10)
 4000 FORMAT(4I10)
 4100 FORMAT(/,'****************************************',/,
     &         'ERROR IN READING UNIVERSAL FILE (LECSTB)',/,
     &         '****************************************')
 4200 FORMAT(/,'******************************************',/,
     &         'END OF THE UNIVERSAL FILE : ERROR (LECSTB)',/,
     &         '******************************************')
!
      RETURN
      END
