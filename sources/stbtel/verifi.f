!                       *****************
                        SUBROUTINE VERIFI
!                       *****************
!
     &(X,Y,IKLE,NCOLOR,TRAV1,EPSI,MESH,NDP,NPOIN,NELEM,NELMAX)
!
!***********************************************************************
! STBTEL  V5P2
!***********************************************************************
!
!brief    Removing gaps in the node numbering and re-ordering elements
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
!| X,Y      |-->| MESH COORDINATES
!| IKLE     |<->| CONNECTIVITY
!| TRAV1,2  |<->| WORKING ARRAYS
!| EPSI     |-->| MINIMUM DISTANCE BETWEEN 2 NODES
!| NCOLOR   |<--| ARRAY OF NODE COLOURS
!| COLOR    |<->| WHETHER NODE COLOURS ARE STORED WITHIN THE GEO
!| MESH     |-->| ELEMENTS TYPES
!| NDP      |-->| NUMBER OF NODES PER ELEMENT
!| NPOIN    |<--| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM    |<--| TOTAL NUMBER OF ELEMENT IN THE MESH
!| NPMAX    |-->| ACTUAL SIZE OF THE NODE-BASED X AND Y ARRAYS
!|          |   | (NPMAX = NPOIN + 0.2*NELEM)
!| NELMAX   |-->| ACTUAL SIZE OF ARRAYS ASSOCIATED TO ELEMENTS
!|          |   | (NELMAX = NELEM + 0.2*NELEM)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_STBTEL, EX_VERIFI => VERIFI
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) ::  MESH , NDP , NELMAX
      INTEGER, INTENT(INOUT) :: NPOIN, NELEM
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,4) , NCOLOR(*)
      INTEGER, INTENT(INOUT) :: TRAV1(*)
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(*) , Y(*)
      DOUBLE PRECISION, INTENT(INOUT) :: EPSI
!
      INTEGER ITEST , ITEST1 , IELEM
!
!=======================================================================
!     CHECKING THAT ALL NODES ARE DISTINCT FROM ONE ANOTHER
!=======================================================================
!
      CALL REMAIL (IKLE,NCOLOR,TRAV1,X,Y,EPSI,
     &             NDP,NPOIN,NELEM,NELMAX)
!
!=======================================================================
!     CHECKING THAT ALL ELEMENTS ARE CORRECTLY ORIENTED
!=======================================================================
!
      ITEST = 0
!
!     QUADRANGLES
!
      IF (MESH.EQ.2) THEN
!
        DO IELEM=1,NELEM
!
          ITEST1 = 0
          CALL CIRCUL (IKLE,ITEST1,IELEM,1,2,3,X,Y,NELMAX)
          CALL CIRCUL (IKLE,ITEST1,IELEM,2,3,4,X,Y,NELMAX)
          CALL CIRCUL (IKLE,ITEST1,IELEM,3,4,1,X,Y,NELMAX)
          CALL CIRCUL (IKLE,ITEST1,IELEM,4,1,2,X,Y,NELMAX)
          IF (ITEST1.GT.0) ITEST = ITEST + 1
!
        ENDDO
!
!       TRIANGLES
!
      ELSE IF (MESH.EQ.3) THEN
!
        DO IELEM=1,NELEM
!
          ITEST1 = 0
          CALL CIRCUL (IKLE,ITEST1,IELEM,1,2,3,X,Y,NELMAX)
          IF (ITEST1.GT.0) ITEST = ITEST + 1
!
        ENDDO
!
      ELSE
        WRITE(LU,3090) MESH
 3090   FORMAT(/,' LECSTB TYPE OF MESH NOT AVAILABLE , MESH = ',I4)
      ENDIF
!
      WRITE(LU,3100) ITEST
 3100 FORMAT(1X,'NUMBER OF ELEMENTS BADLY ORIENTED : ',I5)
!
      RETURN
      END
