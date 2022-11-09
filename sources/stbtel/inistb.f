!                       *****************
                        SUBROUTINE INISTB
!                       *****************
!
     &(NPOIN1,TYPELE,MAILLE,PRECIS,NGEO,NSEC2,NSEC11,NSEC12)
!
!***********************************************************************
!   STBTEL V5P1
!***********************************************************************
!
!brief    Count the actual number of nodes and elemnts of a
!+           SUPERTAB universal file
!
!history  J.C. GALLAND (LNH)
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
!| NPOIN1      |<--| ACTUAL NUMBER OF NODES IN THE MESH
!|             |   | (NPOIN IS THE MAX NODE INDEX BECAUSE SUPERTAB
!|             |   |  KEEPS HOLES IN ITS NODE NUMBERING
!| TYPELE      |-->| ELEMENT TYPES
!| MESH        |<--| MESH
!| NDP         |-->| NUMBER OF NODES PER ELEMENT
!| NPOIN       |<--| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM       |<--| TOTAL NUMBER OF ELEMENT IN THE MESH
!| NPMAX       |-->| ACTUAL SIZE OF THE NODE-BASED X AND Y ARRAYS
!|             |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX      |-->| ACTUAL SIZE OF THE ELEMENT6BASED ARRAYS
!|             |   | (NELMAX = NELEM + 0.2*NELEM)
!| NRES        |-->| INDEX REFERING TO THE SERAFIN FILE
!| NGEO        |-->| INDEX REFERING TO THE MESH GENERATOR FILE
!| NLIM        |-->| INDEX REFERING TO THE DYNAM FILE
!| NFO1        |-->| INDEX REFERING TO THE TRIANGLE TRIGRID FILE
!| NSEC11      |-->| INDEX REFERING TO THE AREA INCLUDING THE NODES
!|             |   |  (SIMPLE PRECISION)
!| NSEC12      |-->| INDEX REFERING TO THE AREA INCLUDING THE NODES
!|             |   |  (DOUBLE PRECISION)
!| NSEC2       |-->| INDEX REFERING TO THE AREA INCLUDING ELEMENTS
!| NSEC3       |-->| INDEX REFERING TO THE AREA INCLUDING THE TITLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN
      IMPLICIT NONE
!
      INTEGER, INTENT(INOUT) :: NPOIN1
      CHARACTER(LEN=11), INTENT(INOUT) :: TYPELE
      CHARACTER(LEN=9), INTENT(IN) ::  MAILLE
      CHARACTER(LEN=6), INTENT(INOUT) ::  PRECIS
      INTEGER, INTENT(IN) :: NSEC11 , NSEC12 , NGEO, NSEC2
!
      DOUBLE PRECISION X1
      INTEGER NPOIN2
      INTEGER N1, NSEC
      INTEGER N2
      INTEGER INDI11 , INDI12 , INDIC2
!
      CHARACTER(LEN=2)  MOINS1
      CHARACTER(LEN=4)  BLANC*4
!
!=======================================================================
!     INITIALISATION
!=======================================================================
!
      REWIND NGEO
      NPOIN1  = 0
      NPOIN2  = 0
      NELEM   = 0
      INDI11  = 0
      INDI12  = 0
      INDIC2  = 0
!
!=======================================================================
!     READING THE FILE AND LOOKING FOR THE NUMBERS NSEC1 AND NSEC2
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
!     NUMBER OF NODES
!=======================================================================
!
!     READING IN SINGLE PRECISION
!
      ELSE IF (NSEC.EQ.NSEC11) THEN
        INDI11 = 1
!
 30     CONTINUE
        READ(NGEO,2000,ERR=110,END=120) NSEC
!
        IF (NSEC.NE.-1) THEN
          NPOIN1 = NPOIN1+1
          NPOIN2 = MAX0(NSEC,NPOIN1)
          GOTO 30
        ELSE
          GOTO 50
        ENDIF
!
!     READING IN DOUBLE PRECISION
!
      ELSE IF (NSEC.EQ.NSEC12) THEN
        INDI12 = 1
!
 31     CONTINUE
        READ(NGEO,2000,ERR=110,END=120) NSEC
!
        IF (NSEC.NE.-1) THEN
          NPOIN1 = NPOIN1+1
          NPOIN2 = MAX0(NSEC,NPOIN1)
        ELSE
          GOTO 50
        ENDIF
!
        READ(NGEO,4000,ERR=110,END=120) X1
!
        GOTO 31
!
!=======================================================================
!     NUMBER AND TYPE OF ELEMENTS
!=======================================================================
!
      ELSE IF (NSEC.EQ.NSEC2) THEN
        INDIC2 = 1
        IF (MAILLE.EQ.'SUPERTAB4') THEN
!     FORMAT SUPERTAB VERSION 4
          READ(NGEO,3000,ERR=110,END=120) N1,N2,MESH
        ELSE
!     FORMAT SUPERTAB VERSION 6
          READ(NGEO,3000,ERR=110,END=120) N1,MESH,N2
        ENDIF
        NELEM = 1
 40     READ(NGEO,2000,ERR=110,END=120) NSEC
        IF (NSEC.NE.-1) THEN
          NELEM = NELEM+1
          GOTO 40
        ELSE
          GOTO 50
        ENDIF
      ENDIF
!
 50   IF ((INDI11.EQ.1.OR.INDI12.EQ.1).AND.INDIC2.EQ.1) THEN
        GOTO 60
      ELSE
        GOTO 10
      ENDIF
!
 110  CONTINUE
      WRITE(LU,4100)
      CALL PLANTE(1)
      STOP
!
 120  CONTINUE
      IF (INDI11.NE.1.AND.INDI12.NE.1) WRITE(LU,4200)
      IF (INDI12.NE.1) WRITE(LU,4300)
      STOP
!
 60   CONTINUE
!
!=======================================================================
!     SETTING VALUES READ TO RELEVANT VARIABLES
!=======================================================================
!
      IF (INDI11.EQ.1) PRECIS='SIMPLE'
      IF (INDI12.EQ.1) PRECIS='DOUBLE'
!
      NELEM =NELEM / 2
!
      NPOIN = NPOIN2
!
!=======================================================================
!     SETTING MESH VARIABLES TO THE TELEMAC STANDARD
!=======================================================================
!
      IF (MESH.EQ.94) THEN
        MESH = 2
        NDP  = 4
        TYPELE = 'QUADRANGLES'
      ELSEIF (MESH.EQ.91) THEN
        MESH = 3
        NDP  = 3
        TYPELE = 'TRIANGLES  '
      ELSE
        WRITE(LU,3140) MESH
 3140   FORMAT(' INISTB : TYPE OF MESH NOT AVAILABLE IN TELEMAC,
     &           MESH = ',I4)
      ENDIF
!
!=======================================================================
!     LISTING RESULTS
!=======================================================================
!
 4100 FORMAT(//,'****************************************',/,
     &          'ERROR IN READING UNIVERSAL FILE (INISTB)',/,
     &          '****************************************')
 4200 FORMAT(//,'********************************************',/,
     &          'END OF THE UNIVERSAL FILE : NO NODE (INISTB)',/,
     &          '********************************************')
 4300 FORMAT(//,'***********************************************',/,
     &          'END OF THE UNIVERSAL FILE : NO ELEMENT (INISTB)',/,
     &          '***********************************************')
 2000 FORMAT(I10)
 3000 FORMAT(3I10)
 4000 FORMAT(D25.16)
!
      RETURN
      END
