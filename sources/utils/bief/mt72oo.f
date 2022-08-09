!                    *****************
                     SUBROUTINE MT72OO
!                    *****************
!
     &( T,O,PPQ,
     &  XMUL,SU,SV,SW,U,V,W,
     &  NELEM,NELMAX,MESH,FORMUL,TDIA,TEXT)
!
!***********************************************************************
! BIEF   V6P2                                   11/11/2011
!***********************************************************************
!
!brief    Element-by-element implicit term in front of the tracer variable
!+        of BCT's implementation of the work of Kurganov Petrovna.
!+        This routine is to do with all fluxes within the domain.
!
!warning  THE ELEMENT IS THE P1 TRIANGLE
!
!history  S.E.BOURBAN (HRW), M.S.TURNBULL (HRW), C.J. CAWTHORN (HRW)
!+        14/07/11
!+        V6P1
!+   Original draft of conceptual code from S.E.BOURBAN (HRW)
!
!history  S.E.BOURBAN (HRW)
!+        11/11/11
!+        V6P2
!+   Re-written for corrections, optimisation, update and various
!+      major and minor edits
!
!history  S.E.BOURBAN (HRW)
!+        10/11/12
!+        V6P2
!+   Completion and validation of the routine while visiting
!+      J-M. HERVOUET (EDF) and R.ATTA (EDF) in Chatou, France
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FORMUL         |---|
!| IKLE1          |-->| TRANSFORMATION FROM LOCAL TO GLOBAL NUMBERING
!| IKLE2          |---|
!| IKLE3          |---|
!| NELEM          |-->| NUMBER OF ELEMENTS IN THE MESH
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS IN THE MESH
!|                |   | (CASE OF ADAPTIVE MESHING)
!| MESH%SURFAC    |-->| AREA OF THE TRIANGLES.
!| TDIA           |---|
!| TEXT           |---|
!| XMUL           |-->| MULTIPLIER
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      USE BIEF, EX_MT72OO => MT72OO # /!\ PUT THIS BACK AS INTERFACE
!
      USE BIEF
!      USE DECLARATIONS_TELEMAC3D, ONLY : MESH2D,MESH3D,DM1,GRAZCO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM,NELMAX
!
      CHARACTER(LEN=1), INTENT(INOUT) :: TDIA,TEXT
      CHARACTER(LEN=16), INTENT(IN) :: FORMUL
!
      INTEGER, INTENT(IN) :: PPQ(6,6)
      DOUBLE PRECISION, INTENT(INOUT) :: T(NELMAX,6),O(NELMAX,30)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*),W(*)
!
!     STRUCTURE OF SAREA AND U,V
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV,SW
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH2D,MESH3D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DECLARATIONS SPECIFIC TO THIS SUBROUTINE
!
      INTEGER :: IELEM2,IELEM3,IETAGE,NETAGE,IP,I1,I2,I3,I4,I5,I6
      INTEGER :: P1,P2,P3,P4,P5,P6,P01,P02,P03
      DOUBLE PRECISION :: X1,Y1,Z1,X2,Y2,Z2,X3,Y3,Z3,
     &                    X4,Y4,Z4,X5,Y5,Z5,X6,Y6,Z6, dZ4,dZ5,dZ6
      DOUBLE PRECISION :: XM,YM,dZM, XC,YC,ZC
      DOUBLE PRECISION :: NX,NY,NZ,MODN,TX,TY,TZ,MODT
      DOUBLE PRECISION :: AM,AP,dA11,dA12,UM,VM,WM,UP,VP,WP,UdotN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!-----------------------------------------------------------------------
      IF( SU%ELM.NE.41 ) THEN
         WRITE(LU,*) 'MT72OO: ARGUMENT U SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SV%ELM.NE.41 ) THEN
         WRITE(LU,*) 'MT72OO: ARGUMENT V SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SW%ELM.NE.41 ) THEN
         WRITE(LU,*) 'MT72OO: ARGUMENT W SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SW%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
!
! ----------------------------------------------------------------------
!
!     INITIALISE UNASSEMBLED ELEMENT MATRICES TO ZERO -- PRISMS
!
      DO IP = 1,6
         CALL OV( 'X=C     ' , T(1,IP) , O , O , 0.D0 , NELEM )
      ENDDO
      DO IP = 1,30
         CALL OV( 'X=C     ' , O(1,IP) , O , O , 0.D0 , NELEM )
      ENDDO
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
               dA11 = ( MODN*dZM/2.D0 )*( AP*( UdotN-AM ) )/( AP-AM )
               dA12 = -( MODN*dZM/2.D0 )*( AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dA11 = 0.D0
               dA12 = 0.D0
            ENDIF
            !dA11 = dA11 * TZ
            !dA12 = dA12 * TZ
            ! Update the element matrix accordingly
            ! Use conservative from to find (dA21=-dA11, dA22=-dA12)
            IF( IP.EQ.1 ) THEN
               T(IELEM3,4) = T(IELEM3,4) + dA11
               O(IELEM3,PPQ(4,5)) = O(IELEM3,PPQ(4,5)) + dA12
               O(IELEM3,PPQ(5,4)) = O(IELEM3,PPQ(5,4)) - dA11
               T(IELEM3,5) = T(IELEM3,5) - dA12
            ELSEIF( IP.EQ.2 ) THEN
               T(IELEM3,5) = T(IELEM3,5) + dA11
               O(IELEM3,PPQ(5,6)) = O(IELEM3,PPQ(5,6)) + dA12
               O(IELEM3,PPQ(6,5)) = O(IELEM3,PPQ(6,5)) - dA11
               T(IELEM3,6) = T(IELEM3,6) - dA12
            ELSE 
               T(IELEM3,6) = T(IELEM3,6) + dA11
               O(IELEM3,PPQ(6,4)) = O(IELEM3,PPQ(6,4)) + dA12
               O(IELEM3,PPQ(4,6)) = O(IELEM3,PPQ(4,6)) - dA11
               T(IELEM3,4) = T(IELEM3,4) - dA12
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
               dA11 = ( MODN*dZM/2.D0 )*( AP*( UdotN-AM ) )/( AP-AM )
               dA12 = -( MODN*dZM/2.D0 )*( AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dA11 = 0.D0
               dA12 = 0.D0
            ENDIF
            !dA11 = dA11 * TZ
            !dA12 = dA12 * TZ
            ! Update the element matrix accordingly
            ! Use conservative from to find (dA21=-dA11, dA22=-dA12)
            IF( IP.EQ.1 ) THEN
               T(IELEM3,1) = T(IELEM3,1) + dA11
               O(IELEM3,PPQ(1,2)) = O(IELEM3,PPQ(1,2)) + dA12
               O(IELEM3,PPQ(2,1)) = O(IELEM3,PPQ(2,1)) - dA11
               T(IELEM3,2) = T(IELEM3,2) - dA12
            ELSEIF( IP.EQ.2 ) THEN
               T(IELEM3,2) = T(IELEM3,2) + dA11
               O(IELEM3,PPQ(2,3)) = O(IELEM3,PPQ(2,3)) + dA12
               O(IELEM3,PPQ(3,2)) = O(IELEM3,PPQ(3,2)) - dA11
               T(IELEM3,3) = T(IELEM3,3) - dA12
            ELSE
               T(IELEM3,3) = T(IELEM3,3) + dA11
               O(IELEM3,PPQ(3,1)) = O(IELEM3,PPQ(3,1)) + dA12
               O(IELEM3,PPQ(1,3)) = O(IELEM3,PPQ(1,3)) - dA11
               T(IELEM3,1) = T(IELEM3,1) - dA12
            ENDIF
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM2 = 1,MESH2D%NELEM
      ENDDO                     ! IETAGE = 1,NETAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOOP THROUGH 3D ELEMENTS
!     (W) FLUXES THROUGH INTERMEDIATE "SIGMA-HORIZONTAL" FACES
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
            !P5 = P2 + MESH2D%NPOIN
            !P6 = P3 + MESH2D%NPOIN
            ! 3D node coordinates
            X1 = MESH3D%X%R(P1)
            Y1 = MESH3D%Y%R(P1)
            !Z1 = ( MESH3D%Z%R(P4) + MESH3D%Z%R(P1) )/2.D0
            X2 = MESH3D%X%R(P2)
            Y2 = MESH3D%Y%R(P2)
            !Z2 = ( MESH3D%Z%R(P5) + MESH3D%Z%R(P2) )/2.D0
            X3 = MESH3D%X%R(P3)
            Y3 = MESH3D%Y%R(P3)
            !Z3 = ( MESH3D%Z%R(P6) + MESH3D%Z%R(P3) )/2.D0
            ! Centroid (XC,YC) and mid-point along segment (XM,YM)
            !XC = ( X1+X2+X3 )/3.D0
            !YC = ( Y1+Y2+Y3 )/3.D0
            !ZC = ( Z1+Z2+Z3 )/3.D0
            ! Calculate u+/u- at the middle of flow-through sub-face
            !UP = 0.D0 !( 11*U(P4)+5*U(P5)+2*U(P6) )/18.D0
            !VP = 0.D0 !( 11*V(P4)+5*V(P5)+2*V(P6) )/18.D0
            !WP = W(P4)
            !UM = 0.D0 !( 11*U(P1)+5*U(P2)+2*U(P3) )/18.D0
            !VM = 0.D0 !( 11*V(P1)+5*V(P2)+2*V(P3) )/18.D0
            !WM = W(P1)
!-----------------------------------------------------------------------
            !XM = ( X4+X5 )/2.D0
            !YM = ( Y4+Y5 )/2.D0
            !ZM = ( Z4+Z5 )/2.D0
            ! direction of the orthogonal to face
            ! (Remember that triangle vertices are indexed ACW)
            !NX = ( YM-Y4 )*( ZC-Z4 ) - ( ZM-Z4 )*( YC-Y4 )
            !NY = ( ZM-Z4 )*( XC-X4 ) - ( XM-X4 )*( ZC-Z4 )
            !NZ = ( XM-X4 )*( YC-Y4 ) - ( YM-Y4 )*( XC-X4 )
            !MODN = SQRT( NX*NX+NY*NY+NZ*NZ )
            !NX   = NX/MODN
            !NY   = NY/MODN
            !NZ   = NZ/MODN
            ! Calculate propagation properties a+/a- projected on edge
            !UdotN = ( (UP+UM)*NX+(VP+VM)*NY+(WP+WM)*NZ )/2.D0
            UdotN = W(P1)
            MODN = ( (X2-X1)*(Y3-Y1)-(X3-X1)*(Y2-Y1) )/6.D0
            AM = MIN( UdotN,0.D0 )
            AP = MAX( UdotN,0.D0 )
            ! Find contributions to RHS vector
            IF( ABS(AP-AM).GT.1.e-15 ) THEN
               dA11 = ( MODN )*( AP*( UdotN-AM ) )/( AP-AM )
               dA12 = -( MODN )*( AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dA11 = 0.D0
               dA12 = 0.D0
            ENDIF
            ! Update the element matrix accordingly
            ! Use conservative from to find (dA21=-dA11, dA22=-dA12)
            IF( IP.EQ.1 ) THEN
               T(IELEM3,4) = T(IELEM3,4) + dA11
               O(IELEM3,PPQ(4,1)) = O(IELEM3,PPQ(4,1)) + dA12
               O(IELEM3,PPQ(1,4)) = O(IELEM3,PPQ(1,4)) - dA11
               T(IELEM3,1) = T(IELEM3,1) - dA12
            ELSEIF( IP.EQ.2 ) THEN
               T(IELEM3,5) = T(IELEM3,5) + dA11
               O(IELEM3,PPQ(5,2)) = O(IELEM3,PPQ(5,2)) + dA12
               O(IELEM3,PPQ(2,5)) = O(IELEM3,PPQ(2,5)) - dA11
               T(IELEM3,2) = T(IELEM3,2) - dA12
            ELSE
               T(IELEM3,6) = T(IELEM3,6) + dA11
               O(IELEM3,PPQ(6,3)) = O(IELEM3,PPQ(6,3)) + dA12
               O(IELEM3,PPQ(3,6)) = O(IELEM3,PPQ(3,6)) - dA11
               T(IELEM3,3) = T(IELEM3,3) - dA12
            ENDIF
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM2 = 1,NELEM
      ENDDO                     ! IETAGE = 1,NETAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
! /!\ (W) FLUXES THROUGH TOP SURFACE TO DEAL WITH METHOD INCONSISTENCY
!
      IETAGE = NETAGE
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
            !P5 = P2 + MESH2D%NPOIN
            !P6 = P3 + MESH2D%NPOIN
            ! 3D node coordinates
            X1 = MESH3D%X%R(P1)
            Y1 = MESH3D%Y%R(P1)
            !Z1 = ( MESH3D%Z%R(P4) + MESH3D%Z%R(P1) )/2.D0
            X2 = MESH3D%X%R(P2)
            Y2 = MESH3D%Y%R(P2)
            !Z2 = ( MESH3D%Z%R(P5) + MESH3D%Z%R(P2) )/2.D0
            X3 = MESH3D%X%R(P3)
            Y3 = MESH3D%Y%R(P3)
            !Z3 = ( MESH3D%Z%R(P6) + MESH3D%Z%R(P3) )/2.D0
!-----------------------------------------------------------------------
            UdotN = -W(P4)
            !IF( UdotN.LT.(0.D0) ) THEN
            !   MODN = ( (X2-X1)*(Y3-Y1)-(X3-X1)*(Y2-Y1) )/6.D0
            !   dA11 = MODN * UdotN
            !ELSE
                  dA11 = 0.D0
            !ENDIF
!-----------------------------------------------------------------------
            ! Update the element matrix accordingly
            ! Use conservative from to find (dA21=-dA11, dA22=-dA12)
            IF( IP.EQ.1 ) THEN
               T(IELEM3,4) = T(IELEM3,4) + dA11
            ELSEIF( IP.EQ.2 ) THEN
               T(IELEM3,5) = T(IELEM3,5) + dA11
            ELSE
               T(IELEM3,6) = T(IELEM3,6) + dA11
            ENDIF
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM2 = 1,NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually DT*TETAT in context)
!
      DO IP = 1,6
         CALL OV( 'X=CX    ' , T(1,IP) , T , T , XMUL , NELEM )
      ENDDO
      DO IP = 1,30
         CALL OV( 'X=CX    ' , O(1,IP) , O , O , XMUL , NELEM )
      ENDDO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
