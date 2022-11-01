!                    *****************
                     SUBROUTINE VC72PP
!                    *****************
!
     &( XMUL,SF,SU,SV,SW,F,U,V,W,
     &  NELEM,NELMAX,MESH2D,MESH3D,W1,W2,W3,W4,W5,W6 )
!
!***********************************************************************
! BIEF   V6P2                                   11/11/2011
!***********************************************************************
!
!brief    Non-assembled explicit term in front of the tracer variable
!+        of BCT's implementation of the work of Kurganov Petrovna.
!+        This routine is to do with all fluxes through the boundaries.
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
!     STRUCTURES OF U, V AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV,SW,SF
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*),W(*),F(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH2D,MESH3D
!
      INTEGER :: IELEM,IP,P1,P2,P4,P5,O1,O2,O4,O5,IETAGE, NETAGE
      integer :: ieleb3
      DOUBLE PRECISION :: NX,NY,MODN,UM,VM,WM,UdotN,ZM
      DOUBLE PRECISION :: AM,AP,dW
!
!-----------------------------------------------------------------------
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!     LIKEWISE F=FBOR, G=HN (should be HBOR!) AND AREA=VECTOR('=MASBAS')
!-----------------------------------------------------------------------
      IF( SF%ELM.NE.71 ) THEN
         WRITE(LU,*) 'VC72PP: ARGUMENT F SHOULD HAVE DISCRETISATION 71'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SF%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SU%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC72PP: ARGUMENT U SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SV%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC72PP: ARGUMENT V SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SW%ELM.NE.41 ) THEN
         WRITE(LU,*) 'VC72PP: ARGUMENT W SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SW%ELM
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
      NETAGE = MESH3D%NPTFR / MESH2D%NPTFR - 1
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
! @note  This part is fully explicit, with no multiplication by 1-TETAT
!
!     LOOP THROUGH VERTICAL
      DO IETAGE = 1,NETAGE
!     LOOP THROUGH BOUNDARY ELEMENTS
      DO IP = 1,MESH2D%NELEB
! ----------------------------------------------------------------------
!
!        CONSIDER ONLY THE TOP (2) NODES OF EACH ELEMENT FOR NOW
         IELEB3=IP+(IETAGE-1)*MESH2D%NELEB
         O1 = MESH3D%IKLBOR%I(IELEB3)
         O2 = MESH3D%IKLBOR%I(IELEB3+MESH3D%NELEBX)
         O4 = MESH3D%IKLBOR%I(IELEB3+3*MESH3D%NELEBX)
         O5 = MESH3D%IKLBOR%I(IELEB3+2*MESH3D%NELEBX)
         P1 = MESH3D%NBOR%I(O1)
         P2 = MESH3D%NBOR%I(O2)
         P4 = MESH3D%NBOR%I(O4)
         P5 = MESH3D%NBOR%I(O5)
         ! Find outward normal 
         ! Warning: Boundary may not be numbered anticlockwise
         !          instead, we need to check which side 
         !          the boundary element is on.
         !          To check this, look at whether P1->P2 is CW or ACW
         IELEM = MESH3D%NELBOR%I(IELEB3)
         IF( MOD(MESH2D%NULONE%I(IP+MESH2D%NELEBX),3) .EQ.
     &      MOD(MESH2D%NULONE%I(IP)+1,3) ) THEN
               ! ANTICLOCKWISE
            NX = ( MESH3D%Y%R(P5)-MESH3D%Y%R(P4) )/2.D0
            NY = ( MESH3D%X%R(P4)-MESH3D%X%R(P5) )/2.D0
         ELSE
               ! CLOCKWISE
            NX = ( MESH3D%Y%R(P4)-MESH3D%Y%R(P5) )/2.D0
            NY = ( MESH3D%X%R(P5)-MESH3D%X%R(P4) )/2.D0
         ENDIF
         MODN = SQRT( NX*NX+NY*NY )
         NX = NX/MODN
         NY = NY/MODN
         ZM = ( MESH3D%Z%R(P5)-MESH3D%Z%R(P2) +
     &          MESH3D%Z%R(P4)-MESH3D%Z%R(P1) )/2.D0
         ! Find u.n at midpoint of boundary face
         UM = ( U(P1)+U(P2)+U(P4)+U(P5) )/4.D0
         VM = ( V(P1)+V(P2)+V(P4)+V(P5) )/4.D0
         UdotN =  UM*NX+VM*NY
         IF( UdotN.LT.0.D0 ) THEN  ! Inflow - treat explicitly.
            dW = UdotN * MODN * ZM / 2.D0 *
     &         ( F(O1)+F(O2)+F(O4)+F(O5) )/4.D0
            IF( MESH2D%NULONE%I(IP).EQ.1 ) THEN
               W1(IELEM) = W1(IELEM) + dW
               W2(IELEM) = W2(IELEM) + dW
               W4(IELEM) = W4(IELEM) + dW
               W5(IELEM) = W5(IELEM) + dW
            ELSEIF( MESH2D%NULONE%I(IP).EQ.2 ) THEN
               W2(IELEM) = W2(IELEM) + dW
               W3(IELEM) = W3(IELEM) + dW
               W5(IELEM) = W5(IELEM) + dW
               W6(IELEM) = W6(IELEM) + dW
            ELSE
               W3(IELEM) = W3(IELEM) + dW
               W1(IELEM) = W1(IELEM) + dW
               W6(IELEM) = W6(IELEM) + dW
               W4(IELEM) = W4(IELEM) + dW
            ENDIF
!        ELSE
!           Outflow - treat implicitly in MT72PP.
         ENDIF
! ----------------------------------------------------------------------
      ENDDO                     ! IP = 1,MESH%NELEB
      ENDDO                     ! IETAGE = 1,NETAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually -DT in context)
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
