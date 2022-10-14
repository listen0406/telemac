!                    *****************
                     SUBROUTINE VC73OO
!                    *****************
!
     &( XMUL,SF,SU,SV,SW,F,U,V,W,
     &  NELEM,NELMAX,MESH2D,MESH3D,W1,W2,W3,W4,W5,W6 )
!
!***********************************************************************
! BIEF   V6P2                                   11/11/2011
!***********************************************************************
!
!brief    Non-assembled explicit term in front of the tracer gradient
!+        of BCT's implementation of the work of Kurganov Petrovna.
!+        This routine is to do with all gradients within the domain.
!
!warning  THE RESULT IS IN W IN NOT ASSEMBLED FORM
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
!| NELEM          |-->| NUMBER OF ELEMENTS IN THE MESH
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS IN THE MESH
!|                |   | (IN CASE OF ADAPTIVE MESH)
!| W1             |---|
!| W2             |---| OUTPUT VECTOR (UNASSEMBLED)
!| W3             |---|
!| XMUL           |-->| MULTIPLICATION FACTOR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!      USE DECLARATIONS_TELEMAC,   ONLY : KNEU
!      USE DECLARATIONS_TELEMAC3D, ONLY : DM1,GRAZCO
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_HALO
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
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV,SW,SF
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*),W(*),F(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH2D,MESH3D
!
      INTEGER :: IELEM2,IELEM3,IETAGE,NETAGE,IP,I1,I2,I3,I4,I5,I6
      INTEGER :: JELEM2,k
      INTEGER :: P1,P2,P3,P4,P5,P6,P01,P02,P03, P4P,P1M
      INTEGER :: O1,O2,O3,O4,O5,O6,O01,O02,O03
      integer :: jpro
      DOUBLE PRECISION :: X1,Y1,Z1,X2,Y2,Z2,X3,Y3,Z3, dZ4P,dZ1M,
     &                    X4,Y4,Z4,X5,Y5,Z5,X6,Y6,Z6, dZ4,dZ5,dZ6
      DOUBLE PRECISION :: XM,YM,dZM, XC,YC,ZC
      DOUBLE PRECISION :: NX,NY,NZ,MODN,TX,TY,TZ,MODT
      DOUBLE PRECISION :: MOD1,MOD2, FMP,FMM
      DOUBLE PRECISION :: DX2,DX3,DY2,DY3,DX5,DY5,DX6,DY6
      DOUBLE PRECISION :: DF1P,DF1M,DF2P,DF2M
      DOUBLE PRECISION :: DFA,DFB,DF1A,DF1B,DF2A,DF2B
      double precision :: dfap,dfam,dfbp,dfbm
      DOUBLE PRECISION :: AM,AP,dW,UM,VM,WM,UP,VP,WP,UdotN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!     LIKEWISE F=dFdx, G=dFdy
!-----------------------------------------------------------------------
      IF( SF%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC73OO: ARGUMENT F SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SF%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF( SU%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC73OO: ARGUMENT U SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF( SV%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC73OO: ARGUMENT V SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF( SW%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC73OO: ARGUMENT W SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SW%ELM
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
            ! Find change in F due to reconstructed gradient (slope terms)
            FMP = ( 5*F(P4)+5*F(P5)+2*F(P6) )/12.D0
            FMM = ( 5*F(P1)+5*F(P2)+2*F(P3) )/12.D0
            ! Limiter around P4
            NX   = XM-X4
            NY   = YM-Y4
            MODN = SQRT( NX*NX+NY*NY )
            NX   = NX/MODN
            NY   = NY/MODN
            JELEM2 =
     &    MESH2D%OPOSUB%I(IELEM2+(2*(MOD(IP-1,3)+1)-1)*MESH2D%NELEM)
            jpro = ipid
            if (ncsize.gt.1) then      
              jpro =
     &    MESH2D%OPOPRO%I(IELEM2+(2*(MOD(IP-1,3)+1)-1)*MESH2D%NELEM)
            endif
            DF1P = 0.D0
            DF1M = 0.D0
            IF( JELEM2.EQ.0 ) JELEM2 = IELEM2
            if ((ncsize.gt.1).and.(jpro.ne.ipid)) then
              ! 3D gradients from top coordinates
              dx5 = x2_list(jelem2)-x1_list(jelem2)
              dy5 = y2_list(jelem2)-y1_list(jelem2)
              dx6 = x3_list(jelem2)-x1_list(jelem2)
              dy6 = y3_list(jelem2)-y1_list(jelem2)
              dfap = fc2_list(jelem2,ietage+1)
     &              -fc1_list(jelem2,ietage+1)
              dfbp = fc3_list(jelem2,ietage+1)
     &              -fc1_list(jelem2,ietage+1)
              ! 3D gradients from bottom coordinates
              dx2 = x2_list(jelem2)-x1_list(jelem2)
              dy2 = y2_list(jelem2)-y1_list(jelem2)
              dx3 = x3_list(jelem2)-x1_list(jelem2)
              dy3 = y3_list(jelem2)-y1_list(jelem2)
              dfam = fc2_list(jelem2,ietage)-fc1_list(jelem2,ietage)
              dfbm = fc3_list(jelem2,ietage)-fc1_list(jelem2,ietage)
            else
              ! Bottom nodes of the neighbouring element
              O01 = MESH3D%IKLE%I(JELEM2+0*NELEM)
              O02 = MESH3D%IKLE%I(JELEM2+1*NELEM)
              O03 = MESH3D%IKLE%I(JELEM2+2*NELEM)
              ! 3D nodes
              O1 = O01 + (IETAGE-1)*MESH2D%NPOIN
              O2 = O02 + (IETAGE-1)*MESH2D%NPOIN
              O3 = O03 + (IETAGE-1)*MESH2D%NPOIN
              O4 = O1 + MESH2D%NPOIN
              O5 = O2 + MESH2D%NPOIN
              O6 = O3 + MESH2D%NPOIN
              ! 3D gradients from top coordinates
              DX5 = MESH3D%X%R(O5)-MESH3D%X%R(O4)
              DY5 = MESH3D%Y%R(O5)-MESH3D%Y%R(O4)
              DX6 = MESH3D%X%R(O6)-MESH3D%X%R(O4)
              DY6 = MESH3D%Y%R(O6)-MESH3D%Y%R(O4)
              DFAP = F(O5)-F(O4)
              DFBP = F(O6)-F(O4)
              ! 3D gradients from bottom coordinates
              DX2 = MESH3D%X%R(O2)-MESH3D%X%R(O1)
              DY2 = MESH3D%Y%R(O2)-MESH3D%Y%R(O1)
              DX3 = MESH3D%X%R(O3)-MESH3D%X%R(O1)
              DY3 = MESH3D%Y%R(O3)-MESH3D%Y%R(O1)
              DFAM = F(O2)-F(O1)
              DFBM = F(O3)-F(O1)
            endif
            DFA = DFAP
            DFB = DFBP
            DF1A = (FMP-F(P4))/MODN
            DF1B = (DFA*DY6-DY5*DFB)/(DX5*DY6-DY5*DX6) * NX +
     &             (DX5*DFB-DFA*DX6)/(DX5*DY6-DY5*DX6) * NY
            IF( DF1A*DF1B .GT. 0.D0 ) THEN
               IF( DF1A .GT. 0.D0 ) THEN
                  DF1P = MIN( DF1A,DF1B )*MODN
               ELSE
                  DF1P = MAX( DF1A,DF1B )*MODN
               ENDIF
            ENDIF
            DFA = DFAM
            DFB = DFBM
            DF1A = (FMM-F(P1))/MODN
            DF1B = (DFA*DY3-DY2*DFB)/(DX2*DY3-DY2*DX3) * NX +
     &             (DX2*DFB-DFA*DX3)/(DX2*DY3-DY2*DX3) * NY
            IF( DF1A*DF1B .GT. 0.D0 ) THEN
               IF( DF1A .GT. 0.D0 ) THEN
                  DF1M = MIN( DF1A,DF1B )*MODN
               ELSE
                  DF1M = MAX( DF1A,DF1B )*MODN
               ENDIF
            ENDIF
            ! Limiter around P5
            NX   = XM-X5
            NY   = YM-Y5
            MODN = SQRT( NX*NX+NY*NY )
            NX   = NX/MODN
            NY   = NY/MODN
            JELEM2 =
     &    MESH2D%OPOSUB%I(IELEM2+(2*(MOD(IP,3)+1)-2)*MESH2D%NELEM)
            jpro = ipid
            if (ncsize.gt.1) then      
              jpro =
     &    MESH2D%OPOPRO%I(IELEM2+(2*(MOD(IP,3)+1)-2)*MESH2D%NELEM)
            endif
            DF2P = 0.D0
            DF2M = 0.D0
            IF( JELEM2.EQ.0 ) JELEM2 = IELEM2
            if ((ncsize.gt.1).and.(jpro.ne.ipid)) then
              ! 3D gradients from top coordinates
              dx5 = x2_list(jelem2)-x1_list(jelem2)
              dy5 = y2_list(jelem2)-y1_list(jelem2)
              dx6 = x3_list(jelem2)-x1_list(jelem2)
              dy6 = y3_list(jelem2)-y1_list(jelem2)
              dfap = fc2_list(jelem2,ietage+1)
     &              -fc1_list(jelem2,ietage+1)
              dfbp = fc3_list(jelem2,ietage+1)
     &              -fc1_list(jelem2,ietage+1)
              ! 3D gradients from bottom coordinates
              dx2 = x2_list(jelem2)-x1_list(jelem2)
              dy2 = y2_list(jelem2)-y1_list(jelem2)
              dx3 = x3_list(jelem2)-x1_list(jelem2)
              dy3 = y3_list(jelem2)-y1_list(jelem2)
              dfam = fc2_list(jelem2,ietage)-fc1_list(jelem2,ietage)
              dfbm = fc3_list(jelem2,ietage)-fc1_list(jelem2,ietage)
            else
              ! Bottom nodes of the neighbouring element
              O01 = MESH3D%IKLE%I(JELEM2+0*NELEM)
              O02 = MESH3D%IKLE%I(JELEM2+1*NELEM)
              O03 = MESH3D%IKLE%I(JELEM2+2*NELEM)
              ! 3D nodes
              O1 = O01 + (IETAGE-1)*MESH2D%NPOIN
              O2 = O02 + (IETAGE-1)*MESH2D%NPOIN
              O3 = O03 + (IETAGE-1)*MESH2D%NPOIN
              O4 = O1 + MESH2D%NPOIN
              O5 = O2 + MESH2D%NPOIN
              O6 = O3 + MESH2D%NPOIN
              ! 3D gradients from top coordinates
              DX5 = MESH3D%X%R(O5)-MESH3D%X%R(O4)
              DY5 = MESH3D%Y%R(O5)-MESH3D%Y%R(O4)
              DX6 = MESH3D%X%R(O6)-MESH3D%X%R(O4)
              DY6 = MESH3D%Y%R(O6)-MESH3D%Y%R(O4)
              DFAP = F(O5)-F(O4)
              DFBP = F(O6)-F(O4)
              ! 3D gradients from bottom coordinates
              DX2 = MESH3D%X%R(O2)-MESH3D%X%R(O1)
              DY2 = MESH3D%Y%R(O2)-MESH3D%Y%R(O1)
              DX3 = MESH3D%X%R(O3)-MESH3D%X%R(O1)
              DY3 = MESH3D%Y%R(O3)-MESH3D%Y%R(O1)
              DFAM = F(O2)-F(O1)
              DFBM = F(O3)-F(O1)
            endif
            ! 3D gradients from top coordinates
            DFA = DFAP
            DFB = DFBP
            DF2A = (FMP-F(P5))/MODN
            DF2B = (DFA*DY6-DY5*DFB)/(DX5*DY6-DY5*DX6) * NX +
     &             (DX5*DFB-DFA*DX6)/(DX5*DY6-DY5*DX6) * NY
            IF( DF2A*DF2B .GT. 0.D0 ) THEN
               IF( DF2A .GT. 0.D0 ) THEN
                  DF2P = MIN( DF2A,DF2B )*MODN
               ELSE
                  DF2P = MAX( DF2A,DF2B )*MODN
               ENDIF
            ENDIF
            ! 3D gradients from bottom coordinates
            DFA = DFAM
            DFB = DFBM
            DF2A = (FMM-F(P2))/MODN
            DF2B = (DFA*DY3-DY2*DFB)/(DX2*DY3-DY2*DX3) * NX +
     &             (DX2*DFB-DFA*DX3)/(DX2*DY3-DY2*DX3) * NY
            IF( DF2A*DF2B .GT. 0.D0 ) THEN
               IF( DF2A .GT. 0.D0 ) THEN
                  DF2M = MIN( DF2A,DF2B )*MODN
               ELSE
                  DF2M = MAX( DF2A,DF2B )*MODN
               ENDIF
            ENDIF
            ! direction of the orthogonal to edge M->C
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
            IF( ABS(AP-AM).GT.1.e-8 ) THEN
               dW = ( MODN*dZM/2.D0 )*                  ! Area through
     &                  ( AP*( UdotN-AM )*DF1P
     &                  - AM*( UdotN-AP )*DF2P )/( AP-AM )
            ELSE
               dW = 0.D0
            ENDIF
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
            IF( ABS(AP-AM).GT.1.e-8 ) THEN
               dW = ( MODN*dZM/2.D0 )*                  ! Area through
     &                  ( AP*( UdotN-AM )*DF1M
     &                  - AM*( UdotN-AP )*DF2M )/( AP-AM )
            ELSE
               dW = 0.D0
            ENDIF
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
            ! 3D node coordinates
            X1 = MESH3D%X%R(P1)
            Y1 = MESH3D%Y%R(P1)
            X2 = MESH3D%X%R(P2)
            Y2 = MESH3D%Y%R(P2)
            X3 = MESH3D%X%R(P3)
            Y3 = MESH3D%Y%R(P3)
            dZ4 = MESH3D%Z%R(P4) - MESH3D%Z%R(P1)
            ! One ETAGE above and 3D gradients from top coordinates
            DF1P = 0.D0
            IF( IETAGE.EQ.NETAGE ) THEN
               DFA = 0.D0
            ELSE
               P4P = P4 + MESH2D%NPOIN
               dZ4P = MESH3D%Z%R(P4P) - MESH3D%Z%R(P4)
               DFA = ( F(P4P)-F(P4) )/dZ4P
            ENDIF
            DFB = ( F(P4)-F(P1) )/dZ4
            IF( DFA*DFB .GT. 0.D0 ) THEN
               IF( DFB .GT. 0.D0 ) THEN
                  DF1P = MIN( DFA,DFB )*dZ4/2.D0
               ELSE
                  DF1P = MAX( DFA,DFB )*dZ4/2.D0
               ENDIF
            ENDIF
            ! One ETAGE below and 3D gradients from bottom coordinates
            DF1M = 0.D0
            IF( IETAGE.EQ.1 ) THEN
               DFB = 0.D0
            ELSE
               P1M = P1 - MESH2D%NPOIN
               dZ1M = MESH3D%Z%R(P1) - MESH3D%Z%R(P1M)
               DFB = ( F(P1)-F(P1M) )/dZ1M
            ENDIF
            DFA = ( F(P4)-F(P1) )/dZ4
            IF( DFA*DFB .GT. 0.D0 ) THEN
               IF( DFA .GT. 0.D0 ) THEN
                  DF1M = MIN( DFA,DFB )*dZ4/2.D0
               ELSE
                  DF1M = MAX( DFA,DFB )*dZ4/2.D0
               ENDIF
            ENDIF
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
            IF( ABS(AP-AM).GT.1.e-8 ) THEN
               dW = ( MODN )*                  ! Area through
     &                  ( AP*( UdotN-AM )*DF1P
     &                  - AM*( UdotN-AP )*DF1M )/( AP-AM )
            ELSE
               dW = 0.D0 !( F(P1)+F(P2) )/2.D0  !/!\ F1 ?
            ENDIF
!-----------------------------------------------------------------------
            IF( IP.EQ.1 ) THEN
               W4(IELEM3) = W4(IELEM3) + dW
               W1(IELEM3) = W1(IELEM3) - dW
            ELSEIF( IP.EQ.2 ) THEN
               W5(IELEM3) = W5(IELEM3) + dW
               W2(IELEM3) = W2(IELEM3) - dW
            ELSE
               W6(IELEM3) = W6(IELEM3) + dW
               W3(IELEM3) = W3(IELEM3) - dW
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
      go to 101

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
               MODN = ( (X2-X1)*(Y3-Y1)-(X3-X1)*(Y2-Y1) )/6.D0
               dW = 0.D0 !MODN * UdotN * F(P4)
            !ELSE
            !   dW = 0.D0
            !ENDIF
!-----------------------------------------------------------------------
            IF( IP.EQ.1 ) THEN
               W4(IELEM3) = W4(IELEM3) + dW
            ELSEIF( IP.EQ.2 ) THEN
               W5(IELEM3) = W5(IELEM3) + dW
            ELSE
               W6(IELEM3) = W6(IELEM3) + dW
            ENDIF
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM2 = 1,NELEM

101   continue
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually -DT*[1-TETAT] in context)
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
