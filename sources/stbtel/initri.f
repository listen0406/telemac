!                       *****************
                        SUBROUTINE INITRI
!                       *****************
!
     &( NPOIN1,TYPELE,NGEO,NFO1)
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Count the actual number of nodes and elemnts of a
!+           TRIGRID file
!
!history  P. LANG (SOGREAH)
!+        07/04/1993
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
      USE DECLARATIONS_STBTEL, ONLY: NELEM,MESH,NDP,NPOIN
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NGEO, NFO1
      INTEGER, INTENT(INOUT) :: NPOIN1
      CHARACTER(LEN=*), INTENT(INOUT) :: TYPELE
!
      CHARACTER(LEN=1)   ZDUMMY
!
      REWIND (NGEO)
      REWIND (NFO1)
      READ (NGEO,*) NPOIN1
      NPOIN = NPOIN1
      NELEM = 0
 1    CONTINUE
        READ (NFO1, '(A1)', END=9000) ZDUMMY
        NELEM = NELEM + 1
      GOTO 1
!
 9000 CONTINUE
      TYPELE = 'TRIANGLES  '
      NDP = 3
      MESH = 3
!
      RETURN
      END
