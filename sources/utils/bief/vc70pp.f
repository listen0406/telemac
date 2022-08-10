!                    *****************
                     SUBROUTINE VC70PP
!                    *****************
!
     &( XMUL,SZ,Z,
     &  NELEM,NELMAX,MESH2D,MESH3D,W1,W2,W3,W4,W5,W6 )
!
!***********************************************************************
! BIEF   V6P3                                                15/04/2013
!***********************************************************************
!
!brief    This calculates the volume around a 3D node, as the product
!+      of the 2D projected area of a node by the dZ of that node.
!+   This is similar to VC00PP('MASBAS2'), which implicitly use MESH%Z.
!+   SZ,Z are here in argument so as to call VC70PP for both
!+      MESH%ZN or MESH%Z.
!
!warning  THE RESULT IS IN W IN NOT ASSEMBLED FORM
!
!history  S.E.BOURBAN (HRW)
!+        15/04/2013
!+        V6P2
!+   Original draft -- calculation based on the sum of prisms.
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
      DOUBLE PRECISION, INTENT(INOUT) :: W1(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W2(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W3(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W4(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W5(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: W6(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
!     STRUCTURES OF Z (Z OR ZN IN CONTEXT)
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SZ
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      DOUBLE PRECISION, INTENT(IN) :: Z(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH2D,MESH3D
!
      INTEGER :: IELEM2,IELEM3,IETAGE,NETAGE
      INTEGER :: P1,P2,P3,P4,P5,P6,P01,P02,P03
      DOUBLE PRECISION :: dW, dX2,dY2,dX3,dY3,
     &                    dZ4,dZ5,dZ6
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!-----------------------------------------------------------------------
      IF( SZ%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC70PP: ARGUMENT Z SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SZ%ELM
         CALL PLANTE(1)
         STOP
      END IF
! 
! ----------------------------------------------------------------------
!
!     INITIALISE UNASSEMBLED VECTORS TO ZERO
!
      CALL OV('X=C     ',W1,W1,W1,0.D0,NELEM)
      CALL OV('X=C     ',W2,W2,W2,0.D0,NELEM)
      CALL OV('X=C     ',W3,W3,W3,0.D0,NELEM)
      CALL OV('X=C     ',W4,W4,W4,0.D0,NELEM)
      CALL OV('X=C     ',W5,W5,W5,0.D0,NELEM)
      CALL OV('X=C     ',W6,W6,W6,0.D0,NELEM)
!
      NETAGE = NELEM / MESH2D%NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOOP THROUGH 3D ELEMENTS
!
      DO IETAGE = 1,NETAGE
!-----------------------------------------------------------------------
      DO IELEM2 = 1,MESH2D%NELEM
         IELEM3 = IELEM2+(IETAGE-1)*MESH2D%NELEM
!-----------------------------------------------------------------------
!
         ! Bottom nodes, the first two nodes define the segment
         P01 = MESH3D%IKLE%I(IELEM2)
         P02 = MESH3D%IKLE%I(IELEM2+NELEM)
         P03 = MESH3D%IKLE%I(IELEM2+2*NELEM)
         ! 3D nodes
         P1 = P01 + (IETAGE-1)*MESH2D%NPOIN
         P2 = P02 + (IETAGE-1)*MESH2D%NPOIN
         P3 = P03 + (IETAGE-1)*MESH2D%NPOIN
         P4 = P1 + MESH2D%NPOIN
         P5 = P2 + MESH2D%NPOIN
         P6 = P3 + MESH2D%NPOIN
         ! 3D node differences in coordinates with origin P1
         dX2 = MESH3D%X%R(P2) - MESH3D%X%R(P1)
         dY2 = MESH3D%Y%R(P2) - MESH3D%Y%R(P1)
         dX3 = MESH3D%X%R(P3) - MESH3D%X%R(P1)
         dY3 = MESH3D%Y%R(P3) - MESH3D%Y%R(P1)
         dZ4 = Z(P4) - Z(P1)
         dZ5 = Z(P5) - Z(P2)
         dZ6 = Z(P6) - Z(P3)
         ! projected area in 2D contributing to P1
         dW = ( dX2*dY3-dX3*dY2 )
!-----------------------------------------------------------------------
!
!     EQUAL CONTRIBUTION TO EACH CORNER OF THE ELEMENT
!
         W1(IELEM3) = W1(IELEM3) + dW * dZ4
         W2(IELEM3) = W2(IELEM3) + dW * dZ5
         W3(IELEM3) = W3(IELEM3) + dW * dZ6
         W4(IELEM3) = W4(IELEM3) + dW * dZ4
         W5(IELEM3) = W5(IELEM3) + dW * dZ5
         W6(IELEM3) = W6(IELEM3) + dW * dZ6
!
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM2 = 1,MESH2D%NELEM
      ENDDO                     ! IETAGE = 1,NETAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually 1 or -1 in context)
!
      ! Final coefficient XMUL/36: XMUL x 1/6 x 1/2
      CALL OV('X=CX    ',W1,W1,W1,(XMUL/12.D0),NELEM)
      CALL OV('X=CX    ',W2,W2,W2,(XMUL/12.D0),NELEM)
      CALL OV('X=CX    ',W3,W3,W3,(XMUL/12.D0),NELEM)
      CALL OV('X=CX    ',W4,W4,W4,(XMUL/12.D0),NELEM)
      CALL OV('X=CX    ',W5,W5,W5,(XMUL/12.D0),NELEM)
      CALL OV('X=CX    ',W6,W6,W6,(XMUL/12.D0),NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
