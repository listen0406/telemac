!                       *****************
                        SUBROUTINE LECADC
!                       *****************
!
     &( X , Y , ZF , IKLE , NGEO )
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Reading the geometry file created by ADCIRC
!
!history  J-M HERVOUET (LNH)
!+        13/08/01
!+        V5P2
!+   Creation of the subroutine
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y      |-->| MESH COORDINATES
!| X1,Y1    |-->| MESH COORDINATES READ AS SINGLE PRECISION
!| IKLE     |<->| CONNECTIVITY
!| TITRE    |<->| TITLE OF THE STUDY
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
      USE DECLARATIONS_STBTEL, ONLY: NELEM,NPOIN,NELMAX
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NGEO
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,4)
      DOUBLE PRECISION, INTENT(INOUT) :: X(*) , Y(*),ZF(*)
!
      INTEGER I,J,IBID
!
!
!=======================================================================
!     INITIALISATION
!=======================================================================
!
!     REWIND NGEO
!
!
!=======================================================================
!    READING COORDINATES
!=======================================================================
!
      DO I=1,NPOIN
        READ(NGEO,*) J,X(I),Y(I),ZF(I)
        IF(I.NE.J) THEN
          WRITE(LU,*) 'ERROR IN THE LIST OF COORDINATES LINE ',I
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDDO
!
!=======================================================================
!     READING THE CONNECTIVITY ARRAY IKLE
!=======================================================================
!
      DO I=1,NELEM
        READ(NGEO,*) J,IBID,IKLE(I,1),IKLE(I,2),IKLE(I,3)
      ENDDO
!
!=======================================================================
!
      RETURN
      END
