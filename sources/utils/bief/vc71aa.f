!                    *****************
                     SUBROUTINE VC71AA
!                    *****************
!
     &( XMUL,SH,SU,SV,H,U,V,
     &  NELEM,NELMAX,MESH,W1,W2,W3 )
!
!***********************************************************************
! BIEF   V6P2                                   15/04/2013
!***********************************************************************
!
!brief    Non-assembled continuity equation in phase with BCT's
!+        implementation of the work of Kurganov and Petrovna.
!+        This routine is sum the horizontal fluxes so to verify the
!+        continuity equation against changes on the water level.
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
!      USE DECLARATIONS_TELEMAC2D, ONLY : GRAV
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
!     STRUCTURES OF U, V AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV,SH
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*),H(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
      INTEGER :: IELEM,IP, P1,P2,P3
      DOUBLE PRECISION :: X1,Y1,X2,Y2,X3,Y3, dZ1,dZ2,dZ3
      DOUBLE PRECISION :: XM,YM,dZM, XC,YC
      DOUBLE PRECISION :: NX,NY,NZ,MODN,TX,TY,TZ
      DOUBLE PRECISION :: AM,AP,dW,UM,VM,UdotN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U AND V DISCRETISED AS LINEAR TRIANGLES
!-----------------------------------------------------------------------
      IF( SH%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC71AA: ARGUMENT H SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SH%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SU%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC71AA: ARGUMENT U SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SV%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC71AA: ARGUMENT V SHOULD HAVE DISCRETISATION 41'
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
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOOP THROUGH 2D ELEMENTS
!     (U,V) HORZONTAL FLUXES THROUGH VERTICAL FACES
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
            ! 2D node coordinates
            X1 = MESH%X%R(P1)
            Y1 = MESH%Y%R(P1)
            dZ1 = H(P1)
            X2 = MESH%X%R(P2)
            Y2 = MESH%Y%R(P2)
            dZ2 = H(P2)
            X3 = MESH%X%R(P3)
            Y3 = MESH%Y%R(P3)
            dZ3 = H(P3)
            ! Centroid (XC,YC) and mid-point along segment (XM,YM)
            XC = ( X1+X2+X3 )/3.D0
            YC = ( Y1+Y2+Y3 )/3.D0
            XM = ( 5*X1+5*X2+2*X3 )/12.D0
            YM = ( 5*Y1+5*Y2+2*Y3 )/12.D0
            dZM = ( 5*dZ1+5*dZ2+2*dZ3 )/12.D0
            ! Direction of the orthogonal to edge M->C
            ! (Remember that triangle vertices are indexed ACW) 
            NX   = 2*( YC-YM )
            NY   = 2*( XM-XC )
            MODN = SQRT( NX*NX+NY*NY )
            NX   = NX/MODN
            NY   = NY/MODN
            ! direction of the orthogonal to mid-face
            ! (Remember that triangle vertices are indexed ACW)
            TX = ( Y2-Y1 )*( dZ3-dZ1 ) - ( dZ2-dZ1 )*( Y3-Y1 )
            TY = ( dZ2-dZ1 )*( X3-X1 ) - ( X2-X1 )*( dZ3-dZ1 )
            TZ = ( X2-X1 )*( Y3-Y1 ) - ( Y2-Y1 )*( X3-X1 )
            ! Calculate u+/u- depth averaged
<<<<<<< .mine
            UM = ( 5*U(P1)+5*U(P2)+2*U(P3) )/12.D0 !+ GRAV * TX / TZ
            VM = ( 5*V(P1)+5*V(P2)+2*V(P3) )/12.D0 !+ GRAV * TY / TZ


=======
c            UM = ( 5*U(P1)+5*U(P2)+2*U(P3) )/12.D0 + GRAV * TX / TZ
c            VM = ( 5*V(P1)+5*V(P2)+2*V(P3) )/12.D0 + GRAV * TY / TZ
            UM = ( 5*U(P1)+5*U(P2)+2*U(P3) )/12.D0
            VM = ( 5*V(P1)+5*V(P2)+2*V(P3) )/12.D0
>>>>>>> .theirs
!-----------------------------------------------------------------------
!
!     CONTRIBUTION TO THE ELEMENT
            ! Calculate propagation properties a+/a- projected on edge
            UdotN = UM*NX+VM*NY
            AM = MIN( UdotN,0.D0 )
            AP = MAX( UdotN,0.D0 )
            ! Find contributions to RHS vector
            IF( ABS(AP-AM).GT.1.e-15 ) THEN
               dW = ( MODN*dZM )*( AP*( UdotN-AM )
     &                           - AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dW = 0.D0
            ENDIF
!            dW = ( MODN*dZM )*UdotN
!            dW = dW * TZ
            ! Contribution to the 2D nodes
            IF( IP.EQ.1 ) THEN
               W1(IELEM) = W1(IELEM) + dW
               W2(IELEM) = W2(IELEM) - dW
            ELSEIF( IP.EQ.2 ) THEN
               W2(IELEM) = W2(IELEM) + dW
               W3(IELEM) = W3(IELEM) - dW
            ELSE
               W3(IELEM) = W3(IELEM) + dW
               W1(IELEM) = W1(IELEM) - dW
            ENDIF
!-----------------------------------------------------------------------
         ENDDO                  ! IP = 1,3
!-----------------------------------------------------------------------
      ENDDO                     ! IELEM = 1,NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually 1 or -1 in context)
!
      CALL OV('X=CX    ',W1,W1,W1,XMUL,NELEM)
      CALL OV('X=CX    ',W2,W2,W2,XMUL,NELEM)
      CALL OV('X=CX    ',W3,W3,W3,XMUL,NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
