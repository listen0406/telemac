!                       *****************
                        SUBROUTINE INIADC
!                       *****************
!
     &(NPOIN1,TYPELE,NSFOND,IHAUT,NGEO,TITRE)
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief
!+      Count the actual number of nodes in the ADCIRC file
!
!history  J.M. HERVOUET (LNH)
!+        13/08/01
!+        V5P2
!+      Creation of the program.
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN1   |<--| ACTUAL NUMBER OF NODES IN THE MESH
!|          |   | (NPOIN IS THE MAX NODE INDEX BECAUSE SUPERTAB
!|          |   |  KEEPS HOLES IN ITS NODE NUMBERING
!| TYPELE   |-->| ELEMENT TYPES
!| MESH     |<--| MESH
!| NDP      |-->| NUMBER OF NODES PER ELEMENT
!| NPOIN    |<--| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM    |<--| TOTAL NUMBER OF ELEMENT IN THE MESH
!| NPMAX    |-->| ACTUAL SIZE OF THE NODE-BASED X AND Y ARRAYS
!|          |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX   |-->| ACTUAL SIZE OF THE ELEMENT6BASED ARRAYS
!|          |   | (NELMAX = NELEM + 0.2*NELEM)
!| NRES     |-->| INDEX REFERING TO THE SERAFIN FILE
!| NGEO     |-->| INDEX REFERING TO THE MESH GENERATOR FILE
!| NLIM     |-->| INDEX REFERING TO THE DYNAM FILE
!| NFO1     |-->| INDEX REFERING TO THE TRIANGLE TRIGRID FILE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NGEO
      INTEGER, INTENT(INOUT) :: NPOIN1 , NSFOND
      INTEGER, INTENT(INOUT) :: IHAUT
!
      CHARACTER(LEN=80), INTENT(INOUT) :: TITRE
      CHARACTER(LEN=11), INTENT(INOUT) :: TYPELE
!
!=======================================================================
!     INITIALISATIONS
!=======================================================================
!
      NSFOND = 2
      REWIND NGEO
!
!=======================================================================
!     LOAD THE FILE AND GO TO 5TH RECORD, SEQUENTIALLY
!=======================================================================
!
      TITRE=' '
      READ(NGEO,*) TITRE(1:24)
      READ(NGEO,*) NELEM,NPOIN
      IHAUT = 0
      NDP   = 3
      NPOIN1= NPOIN
      MESH = 3
      TYPELE = 'TRIANGLES  '
!
!-----------------------------------------------------------------------
!
      RETURN
      END
