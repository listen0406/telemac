!                    *****************
                     SUBROUTINE VC70CC
!                    *****************
!
     &( XMUL,SH,SZ,H,Z,
     &  NELEM,NELMAX,MESH,W1,W2,W3 )
!
!***********************************************************************
! BIEF   V6P3                                                15/04/2013
!***********************************************************************
!
!brief    This accurately calculates the volume around a 2D node, as
!+      the sum of all 3D sub-wedges (not necessarily prisms) around
!+      the node. A sub-wedge link one node to the mid-point on one
!+      adjoin segment and the centroid.
!+   One wedge is split in 6 sub-wedges
!+   This is different from VC00AA('MASBAS2'), which only
!+      multiply the 2D area of a node by the dZ of that node.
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
      TYPE(BIEF_OBJ), INTENT(IN) :: SH,SZ
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      DOUBLE PRECISION, INTENT(IN) :: H(*),Z(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
      INTEGER :: IELEM,IP, P1,P2,P3
      DOUBLE PRECISION :: dW, X1,Y1,Z1,H1,X2,Y2,Z2,H2,X3,Y3,Z3,H3,
     &    XM,YM,ZM,HM,XC,YC,ZC,HC, dX2,dY2,dZ2,dX3,dY3,dZ3,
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
      IF( SZ%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC70CC: ARGUMENT Z SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SZ%ELM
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
!     LOOP THROUGH THE 3 EDGES OF EACH ELEMENT
         DO IP = 1,3
            ! The first two nodes define the segment considered
            P1 = MESH%IKLE%I(IELEM+MOD(IP-1,3)*NELEM) ! start of edge
            P2 = MESH%IKLE%I(IELEM+MOD(IP,3)*NELEM)   ! end of edge
            P3 = MESH%IKLE%I(IELEM+MOD(IP+1,3)*NELEM) ! other node
            ! 3D node coordinates
            X1 = MESH%X%R(P1)
            Y1 = MESH%Y%R(P1)
            Z1 = Z(P1)
            H1 = H(P1)
            X2 = MESH%X%R(P2)
            Y2 = MESH%Y%R(P2)
            Z2 = Z(P2)
            H2 = H(P2)
            X3 = MESH%X%R(P3)
            Y3 = MESH%Y%R(P3)
            Z3 = Z(P3)
            H3 = H(P3)
            ! Centroid (XC,YC,ZC) and mid-point edge (XM,YM,ZM)
            XC = ( X1+X2+X3 )/3.D0
            YC = ( Y1+Y2+Y3 )/3.D0
            ZC = ( Z1+Z2+Z3 )/3.D0
            HC = ( H1+H2+H3 )/3.D0
            XM = ( X1+X2 )/2.D0
            YM = ( Y1+Y2 )/2.D0
            ZM = ( Z1+Z2 )/2.D0
            HM = ( H1+H2 )/2.D0
!-----------------------------------------------------------------------
!
!     CONTRIBUTION TO WEDGE BASED ON P1.PM.PC
!
            dW = 0.D0
            ! differences in coordinates with origin P1
            dX2 = XM - X1
            dY2 = YM - Y1
            dZ2 = ZM - Z1
            dX3 = XC - X1
            dY3 = YC - Y1
            dZ3 = ZC - Z1
            dX4 = 0.D0
            dY4 = 0.D0
            dZ4 = H1              ! /!\ H is water depth
            dX5 = dX2
            dY5 = dY2
            dZ5 = HM+ZM - Z1      ! /!\ H is water depth
            dX6 = dX3
            dY6 = dY3
            dZ6 = HC+ZC - Z1      ! /!\ H is water depth
            ! 1st of 3 tetrahedron: P6.P4.P5 - P1
            dW = dW + dX6*( dY4*dZ5-dZ4*dY5 )
     &              + dY6*( dZ4*dX5-dX4*dZ5 )
     &              + dZ6*( dX4*dY5-dY4*dX5 )
            ! 2nd of 3 tetrahedron: P6.P5.P2 - P1
            dW = dW + dX6*( dY5*dZ2-dZ5*dY2 )
     &              + dY6*( dZ5*dX2-dX5*dZ2 )
     &              + dZ6*( dX5*dY2-dY5*dX2 )
            ! 3rd of 3 tetrahedron: P2.P3.P6 - P1
            dW = dW + dX2*( dY3*dZ6-dZ3*dY6 )
     &              + dY2*( dZ3*dX6-dX3*dZ6 )
     &              + dZ2*( dX3*dY6-dY3*dX6 )
            ! Contribution to the 2D nodes
            IF( IP.EQ.1 ) THEN
               W1(IELEM) = W1(IELEM) + dW
            ELSEIF( IP.EQ.2 ) THEN
               W2(IELEM) = W2(IELEM) + dW
            ELSE
               W3(IELEM) = W3(IELEM) + dW
            ENDIF
!-----------------------------------------------------------------------
!
!     CONTRIBUTION TO WEDGE BASED ON P2.PC.PM
!
            dW = 0.D0
            ! differences in coordinates with origin P2
            dX2 = XC - X2
            dY2 = YC - Y2
            dZ2 = ZC - Z2
            dX3 = XM - X2
            dY3 = YM - Y2
            dZ3 = ZM - Z2
            dX4 = 0.D0
            dY4 = 0.D0
            dZ4 = H2              ! /!\ H is water depth
            dX5 = dX2
            dY5 = dY2
            dZ5 = HC+ZC - Z2      ! /!\ H is water depth
            dX6 = dX3
            dY6 = dY3
            dZ6 = HM+ZM - Z2      ! /!\ H is water depth
            ! 1st of 3 tetrahedron: P6.P4.P5 - P1
            dW = dW + dX6*( dY4*dZ5-dZ4*dY5 )
     &              + dY6*( dZ4*dX5-dX4*dZ5 )
     &              + dZ6*( dX4*dY5-dY4*dX5 )
            ! 2nd of 3 tetrahedron: P6.P5.P2 - P1
            dW = dW + dX6*( dY5*dZ2-dZ5*dY2 )
     &              + dY6*( dZ5*dX2-dX5*dZ2 )
     &              + dZ6*( dX5*dY2-dY5*dX2 )
            ! 3rd of 3 tetrahedron: P2.P3.P6 - P1
            dW = dW + dX2*( dY3*dZ6-dZ3*dY6 )
     &              + dY2*( dZ3*dX6-dX3*dZ6 )
     &              + dZ2*( dX3*dY6-dY3*dX6 )
            ! Contribution to the 2D nodes
            IF( IP.EQ.1 ) THEN
               W2(IELEM) = W2(IELEM) + dW
            ELSEIF( IP.EQ.2 ) THEN
               W3(IELEM) = W3(IELEM) + dW
            ELSE
               W1(IELEM) = W1(IELEM) + dW
            ENDIF
!
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM = 1,NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually 1 or -1 in context)
!
      ! Final coefficient XMUL/6: (since VolTetra = | a.(b x c) |/6. )
      CALL OV('X=CX    ',W1,W1,W1,(XMUL/6.D0),NELEM)
      CALL OV('X=CX    ',W2,W2,W2,(XMUL/6.D0),NELEM)
      CALL OV('X=CX    ',W3,W3,W3,(XMUL/6.D0),NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
