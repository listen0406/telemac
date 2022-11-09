!                       *****************
                        SUBROUTINE INISIM
!                       *****************
!
     &(NPOIN1,TYPELE,INOP5,NGEO)
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Count the actual number of nodes and number of elemnts
!+           as well as the length of the array NOP5 in the SIMAIL
!+           mesh generator file
!
!history  J.C. GALLAND (LNH)
!+        25/02/92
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
!| NPOIN1        |<--| ACTUAL NUMBER OF NODES IN THE MESH
!|               |   | (NPOIN IS THE MAX NODE INDEX BECAUSE SUPERTAB
!|               |   |  KEEPS HOLES IN ITS NODE NUMBERING
!| TYPELE        |-->| ELEMENT TYPES
!| MESH          |<--| MESH
!| NDP           |-->| NUMBER OF NODES PER ELEMENT
!| NPOIN         |<--| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM         |<--| TOTAL NUMBER OF ELEMENT IN THE MESH
!| NPMAX         |-->| ACTUAL SIZE OF THE NODE-BASED X AND Y ARRAYS
!|               |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX        |-->| ACTUAL SIZE OF THE ELEMENT6BASED ARRAYS
!|               |   | (NELMAX = NELEM + 0.2*NELEM)
!| NRES          |-->| INDEX REFERING TO THE SERAFIN FILE
!| NGEO          |-->| INDEX REFERING TO THE MESH GENERATOR FILE
!| NLIM          |-->| INDEX REFERING TO THE DYNAM FILE
!| NFO1          |-->| INDEX REFERING TO THE TRIANGLE TRIGRID FILE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN
!
      IMPLICIT NONE
      !
      INTEGER, INTENT(INOUT) :: NPOIN1,INOP5
      INTEGER, INTENT(IN) :: NGEO
      CHARACTER(LEN=11), INTENT(INOUT) :: TYPELE
!
      INTEGER IA(32),LONG,I,J,NTASD,MESHT,MESHQ
!
!=======================================================================
!     INITIALISATION
!=======================================================================
!
      REWIND NGEO
      NPOIN  = 0
      NPOIN1 = 0
      NELEM  = 0
!
!=======================================================================
!     PARTIALLY READ THE 1ST RECORD
!=======================================================================
!
      READ(NGEO,ERR=110,END=120) LONG,(IA(I),I=1,MIN(LONG,32))
!
!=======================================================================
!     PARTIALLY READ ARRAY NOP0
!     COUNT THE NUMBER OF ASSOCIATED ARRAYS, NTASD
!=======================================================================
!
      READ(NGEO,ERR=110,END=120) LONG,(IA(I),I=1,32)
      NTASD = IA(32)
!
!=======================================================================
!     READ THE ARRAY NOP1 AND ASSOCIATED ARRAYS
!=======================================================================
!
      IF (NTASD.GT.0) THEN
        READ(NGEO,ERR=110,END=120) LONG,(IA(I),I=1,MIN(LONG,32))
        DO I=1,NTASD
          READ(NGEO,ERR=110,END=120) LONG,(IA(J),J=1,MIN(LONG,32))
        ENDDO
      ENDIF
!
!=======================================================================
!     READ THE ARRAY NOP2
!     READ THE NUMBER OF NODES, NUMBER OF ELEMENTS, THE TYPE OF ELEMENTS
!     AND THE LENGTH OF THE ARRAY NOP5 (IKLE)
!     SET THE VALUES READ TO THE RELEVANT VARIABLES
!=======================================================================
!
      READ(NGEO,ERR=110,END=120) LONG,(IA(I),I=1,MIN(LONG,32))
      NPOIN1 = IA(15)
      NELEM  = IA(5)
      MESHT  = IA(8)
      MESHQ  = IA(9)
      INOP5  = IA(26)
!
      NPOIN = NPOIN1
!
!=======================================================================
!     CHANGING THE MESH VALUES TO THE TELEMAC STANDARD
!=======================================================================
!
      IF (MESHQ.NE.0) THEN
        MESH = 2
        NDP  = 4
        TYPELE = 'QUADRANGLES'
      ELSEIF (MESHT.NE.0) THEN
        MESH = 3
        NDP  = 3
        TYPELE = 'TRIANGLES  '
      ELSE
        WRITE(LU,3100)
        CALL PLANTE(1)
        STOP
      ENDIF
!
      GOTO 20
!
 110  CONTINUE
      WRITE(LU,4100)
 120  CONTINUE
      WRITE(LU,4200)
!
20    CONTINUE
!
!=======================================================================
!     ISTING RESULTS
!=======================================================================
!
 3100 FORMAT(/,'*************************************************'
     &      ,/,'INISIM : TELEMAC DOESN''T WORK WITH MESHES MIXING '
     &      ,/,'         TRIANGLES AND QUADRILATERALS',
     &      /,'**************************************************')
 4100 FORMAT(//,'*************************************',/,
     &          'INISIM : ERROR IN READING FILE SIMAIL',/,
     &          '*************************************',//)
 4200 FORMAT(//,'*************************************************',/,
     &          'INISIM : ATTEMPT TO READ AFTER END OF FILE SIMAIL',/,
     &          '*************************************************',//)
!
      RETURN
      END
