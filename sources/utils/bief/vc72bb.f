!                    *****************
                     SUBROUTINE VC72BB
!                    *****************
!
     &( XMUL,SF,SU,SV,F,U,V,
     &  NELEM,NELMAX,W1,W2,W3 )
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
!      USE DECLARATIONS_TELEMAC,   ONLY : KNEU
!      USE DECLARATIONS_TELEMAC2D, ONLY : MESH,LIMTRA
      USE DECLARATIONS_TELEMAC2D, ONLY : MESH
!
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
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
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV,SF
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*),F(*)
!
      INTEGER :: IELEM,IP,P1,P2
      DOUBLE PRECISION :: NX,NY,MODN,UM,VM,UdotN
      DOUBLE PRECISION :: AM,AP,dW
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!     LIKEWISE F=FBOR
!-----------------------------------------------------------------------
      IF( SF%ELM.NE.1 ) THEN
         WRITE(LU,*) 'VC72BB: ARGUMENT F SHOULD HAVE DISCRETISATION 1'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SF%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SU%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC72BB: ARGUMENT U SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SV%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC72BB: ARGUMENT V SHOULD HAVE DISCRETISATION 11'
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
! @note  This part is fully explicit, with no multiplication by 1-TETAT
!
!     LOOP THROUGH BOUNDARY SEGMENTS
      DO IP = 1,MESH%NPTFR
! ----------------------------------------------------------------------
         P1 = MESH%NBOR%I(IP)
         P2 = MESH%NBOR%I(MESH%KP1BOR%I(IP))
         ! (P1,P2) is an open boundary if LIMTRA != KNEU
!         IF( LIMTRA%I(IP).NE.KNEU .AND. 
!     &      LIMTRA%I(MESH%KP1BOR%I(IP)).NE.KNEU ) THEN
            ! Find outward normal 
            ! Warning: Boundary may not be numbered anticlockwise
            !          instead, we need to check which side 
            !          the boundary element is on.
            !          To check this, look at whether P1->P2 is CW or ACW
            IELEM = MESH%NELBOR%I(IP)
            IF( MOD(MESH%NULONE%I(IP+MESH%NPTFR),3) .EQ.
     &         MOD(MESH%NULONE%I(IP)+1,3) ) THEN
               ! ANTICLOCKWISE
               NX = ( MESH%Y%R(P2)-MESH%Y%R(P1) )/2.D0
               NY = ( MESH%X%R(P1)-MESH%X%R(P2) )/2.D0
            ELSE
               ! CLOCKWISE
               NX = ( MESH%Y%R(P1)-MESH%Y%R(P2) )/2.D0
               NY = ( MESH%X%R(P2)-MESH%X%R(P1) )/2.D0
            ENDIF
            MODN = SQRT (NX*NX+NY*NY )
            NX = NX/MODN
            NY = NY/MODN
            ! Find u.n at midpoint at adjoint mesh edge
            UM = ( U(P1)+U(P2) )/2.D0
            VM = ( V(P1)+V(P2) )/2.D0
            UdotN =  UM*NX+VM*NY
            IF( UdotN.LT.0.D0 ) THEN  ! Inflow - treat explicitly.
               dW = UdotN * MODN * ( F(IP)+F(MESH%KP1BOR%I(IP)) )/2.D0
               IF( MESH%NULONE%I(IP).EQ.1 ) THEN
                  W1(IELEM) = W1(IELEM) + dW
                  W2(IELEM) = W2(IELEM) + dW
               ELSEIF( MESH%NULONE%I(IP).EQ.2 ) THEN
                  W2(IELEM) = W2(IELEM) + dW
                  W3(IELEM) = W3(IELEM) + dW
               ELSE
                  W3(IELEM) = W3(IELEM) + dW
                  W1(IELEM) = W1(IELEM) + dW
               ENDIF
!           ELSE
!              Outflow - treat implicitly in MT72PP.       
            ENDIF
!         ENDIF                  ! ....NE.KNEU
! ----------------------------------------------------------------------
      ENDDO                     ! IP = 1,MESH%NPTFR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually -DT in context)
!
      CALL OV('X=CX    ',W1,W1,W1,XMUL,NELEM)
      CALL OV('X=CX    ',W2,W2,W2,XMUL,NELEM)
      CALL OV('X=CX    ',W3,W3,W3,XMUL,NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
