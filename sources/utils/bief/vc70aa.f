!                    *****************
                     SUBROUTINE VC70AA
!                    *****************
!
     &( XMUL,SH,H,
     &  NELEM,NELMAX,MESH,W1,W2,W3 )
!
!***********************************************************************
! BIEF   V6P3                                                15/04/2013
!***********************************************************************
!
!brief    This accurately calculates the volume around a 2D node, as
!+       the product of the 2D projected area of a node by the dZ of
!+       that node.
!+   This is different from VC00AA(), which implicitly use MESH%Z.
!+   SH,H are in argument so as to call VC70CC for HN or H
!
!warning  THE RESULT IS IN W IN NOT ASSEMBLED FORM
!
!history  S.E.BOURBAN (HRW)
!+        15/04/2013
!+        V6P3
!+   Original draft -- calculation based on the volumes of each of the
!+      3 tetrahedra included within each wedge.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NELEM          |-->| NOMBRE D'ELEMENTS DU MAILLAGE.
!| NELMAX         |-->| NOMBRE MAXIMUM D'ELEMENTS DU MAILLAGE.
!|                |   | (CAS D'UN MAILLAGE ADAPTATIF)
!| W1             |---|
!| W2             |---| OUTPUT VECTOR (UNASSEMBLED)
!| W3             |---|
!| XMUL           |-->| COEFFICIENT MULTIPLICATEUR.
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT)::W1(NELMAX),W2(NELMAX),W3(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
!     STRUCTURES OF Z (Z OR ZN IN CONTEXT)
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SH
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      DOUBLE PRECISION, INTENT(IN) :: H(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
      INTEGER :: IELEM,IP, P1,P2,P3, P4,P5,P6
      DOUBLE PRECISION :: dW, dX2,dY2,dZ2,dX3,dY3,dZ3,
     &                        dX4,dY4,dZ4,dX5,dY5,dZ5,dX6,dY6,dZ6
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!-----------------------------------------------------------------------
      IF( SH%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC70CC: ARGUMENT H SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SH%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
! 
! ----------------------------------------------------------------------
!
!     INITIALISE UNASSEMBLED VECTORS TO ZERO
!
      CALL OV('X=C     ',W1,W1,W1,0.D0,NELEM)
      CALL OV('X=C     ',W2,W2,W2,0.D0,NELEM)
      CALL OV('X=C     ',W3,W3,W3,0.D0,NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOOP THROUGH 2D ELEMENTS
!
      DO IELEM = 1,NELEM
!-----------------------------------------------------------------------
!
         dW = 0.D0
         ! The first two nodes define the segment
         P1 = MESH%IKLE%I(IELEM)         ! start of edge
         P2 = MESH%IKLE%I(IELEM+NELEM)   ! end of edge
         P3 = MESH%IKLE%I(IELEM+2*NELEM) ! other node
         P4 = P1
         P5 = P2
         P6 = P3
         ! 2D node differences in coordinates with origin P1
         dX2 = MESH%X%R(P2) - MESH%X%R(P1)
         dY2 = MESH%Y%R(P2) - MESH%Y%R(P1)
         dX3 = MESH%X%R(P3) - MESH%X%R(P1)
         dY3 = MESH%Y%R(P3) - MESH%Y%R(P1)
         ! projected area in 2D contributing to P1
         dW = ( dX2*dY3-dX3*dY2 )
!-----------------------------------------------------------------------
!
!     EQUAL CONTRIBUTION TO EACH CORNER OF THE ELEMENT
!
         W1(IELEM) = W1(IELEM) + dW * H(P1)
         W2(IELEM) = W2(IELEM) + dW * H(P2)
         W3(IELEM) = W3(IELEM) + dW * H(P3)
!
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM = 1,NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually 1 or -1 in context)
!
      ! Final coefficient XMUL/36: XMUL x 1/6
      CALL OV('X=CX    ',W1,W1,W1,(XMUL/6.D0),NELEM)
      CALL OV('X=CX    ',W2,W2,W2,(XMUL/6.D0),NELEM)
      CALL OV('X=CX    ',W3,W3,W3,(XMUL/6.D0),NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
