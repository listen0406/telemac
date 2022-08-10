!                    *****************
                     SUBROUTINE VC71PP
!                    *****************
!
     &( XMUL,SU,SV,U,V,
     &  NELEM,NELMAX,MESH2D,MESH3D,W1,W2,W3,W4,W5,W6 )
!
!***********************************************************************
! BIEF   V6P2                                   15/04/2013
!***********************************************************************
!
!brief    Non-assembled continuity equation in phase with BCT's
!+        implementation of the work of Kurganov and Petrovna.
!+        This routine sums the horizontal fluxes so to set the
!+        residual fluxes projected as a vertical velocity component.
!
!warning  THE RESULT IS IN W IN NOT ASSEMBLED FORM
!
!history  S.E.BOURBAN (HRW)
!+        15/04/2013
!+        V6P2
!+   Original draft and validation of the subroutine while visiting
!+      J-M. HERVOUET (EDF) and R.ATTA (EDF) in Chatou, France
!+      in particular the addition of -G*GRAD( dH ) to the advection
!+      field
!
!todo     S.E.BOURBAN (HRW)
!+  Change the advection field to BCT's advection when implemented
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
!      USE DECLARATIONS_TELEMAC3D, ONLY : DM1,GRAZCO,GRAV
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
!     STRUCTURES OF U, V AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH2D,MESH3D
!
      INTEGER :: IELEM2,IELEM3,IETAGE,NETAGE,IP,I1,I2,I3,I4,I5,I6
      INTEGER :: P1,P2,P3,P4,P5,P6,P01,P02,P03
      DOUBLE PRECISION :: X1,Y1,Z1,X2,Y2,Z2,X3,Y3,Z3,
     &                    X4,Y4,Z4,X5,Y5,Z5,X6,Y6,Z6, dZ4,dZ5,dZ6
      DOUBLE PRECISION :: XM,YM,dZM, XC,YC,ZC
      DOUBLE PRECISION :: NX,NY,NZ,MODN,TX,TY,TZ,MODT
      DOUBLE PRECISION :: AM,AP,dW,UM,VM,WM,UP,VP,WP,UdotN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U AND V DISCRETISED AS LINEAR TRIANGLES
!-----------------------------------------------------------------------
      IF( SU%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC71PP: ARGUMENT U SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SV%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC71PP: ARGUMENT V SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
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
      CALL OV('X=C     ',W4,W4,W4,0.D0,NELEM)
      CALL OV('X=C     ',W5,W5,W5,0.D0,NELEM)
      CALL OV('X=C     ',W6,W6,W6,0.D0,NELEM)
!
      NETAGE = NELEM / MESH2D%NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOOP THROUGH 3D ELEMENTS
!     (U,V) HORZONTAL FLUXES THROUGH VERTICAL FACES BETWEEN 2 LAYERS
!
      DO IETAGE = 1,NETAGE
!-----------------------------------------------------------------------
      DO IELEM2 = 1,MESH2D%NELEM
         IELEM3 = IELEM2+(IETAGE-1)*MESH2D%NELEM
!-----------------------------------------------------------------------
!
!     LOOP THROUGH THE TOP (3) EDGES OF EACH ELEMENT
         DO IP = 1,3
            ! Bottom nodes, the first two nodes define the segment
            P01 = MESH3D%IKLE%I(IELEM2+MOD(IP-1,3)*NELEM)
            P02 = MESH3D%IKLE%I(IELEM2+MOD(IP,3)*NELEM)
            P03 = MESH3D%IKLE%I(IELEM2+MOD(IP+1,3)*NELEM)
            ! 3D nodes
            P1 = P01 + (IETAGE-1)*MESH2D%NPOIN
            P2 = P02 + (IETAGE-1)*MESH2D%NPOIN
            P3 = P03 + (IETAGE-1)*MESH2D%NPOIN
            P4 = P1 + MESH2D%NPOIN
            P5 = P2 + MESH2D%NPOIN
            P6 = P3 + MESH2D%NPOIN
            ! 3D node coordinates
            X4 = MESH3D%X%R(P4)
            Y4 = MESH3D%Y%R(P4)
            Z4 = ( MESH3D%Z%R(P4) + MESH3D%Z%R(P1) )/2.D0
            dZ4 = MESH3D%Z%R(P4) - MESH3D%Z%R(P1)
            X5 = MESH3D%X%R(P5)
            Y5 = MESH3D%Y%R(P5)
            Z5 = ( MESH3D%Z%R(P5) + MESH3D%Z%R(P2) )/2.D0
            dZ5 = MESH3D%Z%R(P5) - MESH3D%Z%R(P2)
            X6 = MESH3D%X%R(P6)
            Y6 = MESH3D%Y%R(P6)
            Z6 = ( MESH3D%Z%R(P6) + MESH3D%Z%R(P3) )/2.D0
            dZ6 = MESH3D%Z%R(P6) - MESH3D%Z%R(P3)
            ! Centroid (XC,YC) and mid-point along segment (XM,YM)
            XC = ( X4+X5+X6 )/3.D0
            YC = ( Y4+Y5+Y6 )/3.D0
            XM = ( 5*X4+5*X5+2*X6 )/12.D0
            YM = ( 5*Y4+5*Y5+2*Y6 )/12.D0
            dZM = ( 5*dZ4+5*dZ5+2*dZ6 )/12.D0
            ! Direction of the orthogonal to edge M->C
            ! (Remember that triangle vertices are indexed ACW) 
            NX   = 2*( YC-YM )
            NY   = 2*( XM-XC )
            MODN = SQRT( NX*NX+NY*NY )
            NX   = NX/MODN
            NY   = NY/MODN
            ! direction of the orthogonal to mid-face
            ! (Remember that triangle vertices are indexed ACW)
            TX = ( Y5-Y4 )*( dZ6-dZ4 ) - ( dZ5-dZ4 )*( Y6-Y4 )
            TY = ( dZ5-dZ4 )*( X6-X4 ) - ( X5-X4 )*( dZ6-dZ4 )
            TZ = ( X5-X4 )*( Y6-Y4 ) - ( Y5-Y4 )*( X6-X4 )
            MODT = SQRT( TX*TX+TY*TY+TZ*TZ )
            TX   = TX/MODT
            TY   = TY/MODT
            TZ   = TZ/MODT
            ! Calculate u+/u- at the middle of the top and bottom edges
            UP = ( 5*U(P4)+5*U(P5)+2*U(P6) )/12.D0
!     &            + DM1%R(IELEM2)*GRAZCO%R(IELEM2)
            VP = ( 5*V(P4)+5*V(P5)+2*V(P6) )/12.D0
!     &            + DM1%R(IELEM2)*GRAZCO%R(IELEM2+MESH2D%NELEM)
            UM = ( 5*U(P1)+5*U(P2)+2*U(P3) )/12.D0
!     &            + DM1%R(IELEM2)*GRAZCO%R(IELEM2)
            VM = ( 5*V(P1)+5*V(P2)+2*V(P3) )/12.D0
!     &            + DM1%R(IELEM2)*GRAZCO%R(IELEM2+MESH2D%NELEM)
!-----------------------------------------------------------------------
!
!     CONTRIBUTION TO THE TOP OF THE ELEMENT
            ! Calculate propagation properties a+/a- projected on edge
            UdotN = ( (3*UP+UM)*NX+(3*VP+VM)*NY )/4.D0
            AM = MIN( UdotN,0.D0 )
            AP = MAX( UdotN,0.D0 )
            ! Find contributions to RHS vector
            IF( ABS(AP-AM).GT.1.e-15 ) THEN
               dW = ( MODN*dZM/2.D0 )*                  ! Area through
     &                  ( AP*( UdotN-AM )
     &                  - AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dW = 0.D0
            ENDIF
!            dW = ( MODN*dZM/2.D0 )*UdotN
!            dW = dW * TZ
            ! Contribution to the top nodes
            IF( IP.EQ.1 ) THEN
               W4(IELEM3) = W4(IELEM3) + dW
               W5(IELEM3) = W5(IELEM3) - dW
            ELSEIF( IP.EQ.2 ) THEN
               W5(IELEM3) = W5(IELEM3) + dW
               W6(IELEM3) = W6(IELEM3) - dW
            ELSE
               W6(IELEM3) = W6(IELEM3) + dW
               W4(IELEM3) = W4(IELEM3) - dW
            ENDIF
!-----------------------------------------------------------------------
!
!     CONTRIBUTION TO THE BOTTOM OF THE ELEMENT
            ! Calculate propagation properties a+/a- projected on edge
            UdotN = ( (UP+3*UM)*NX+(VP+3*VM)*NY )/4.D0
            AM = MIN( UdotN,0.D0 )
            AP = MAX( UdotN,0.D0 )
            ! Find contributions to RHS vector
            IF( ABS(AP-AM).GT.1.e-15 ) THEN
               dW = ( MODN*dZM/2.D0 )*                  ! Area through
     &                  ( AP*( UdotN-AM )
     &                  - AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dW = 0.D0
            ENDIF
!            dW = ( MODN*dZM/2.D0 )*UdotN
!            dW = dW * TZ
            ! Contribution to the bottom nodes
            IF( IP.EQ.1 ) THEN
               W1(IELEM3) = W1(IELEM3) + dW
               W2(IELEM3) = W2(IELEM3) - dW
            ELSEIF( IP.EQ.2 ) THEN
               W2(IELEM3) = W2(IELEM3) + dW
               W3(IELEM3) = W3(IELEM3) - dW
            ELSE
               W3(IELEM3) = W3(IELEM3) + dW
               W1(IELEM3) = W1(IELEM3) - dW
            ENDIF
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM2 = 1,MESH2D%NELEM
      ENDDO                     ! IETAGE = 1,NETAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually 1 or -1 in context)
!
      CALL OV('X=CX    ',W1,W1,W1,XMUL,NELEM)
      CALL OV('X=CX    ',W2,W2,W2,XMUL,NELEM)
      CALL OV('X=CX    ',W3,W3,W3,XMUL,NELEM)
      CALL OV('X=CX    ',W4,W4,W4,XMUL,NELEM)
      CALL OV('X=CX    ',W5,W5,W5,XMUL,NELEM)
      CALL OV('X=CX    ',W6,W6,W6,XMUL,NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
