!                    *****************
                     SUBROUTINE MT72BB
!                    *****************
!
     &( A11 , A12 , A13 ,
     &  A21 , A22 , A23 ,
     &  A31 , A32 , A33 ,
     &  XMUL,SU,SV,U,V,
     &  NELEM,NELMAX,MESH,FORMUL,TDIA,TEXT)
!
!***********************************************************************
! BIEF   V6P2                                   11/11/2011
!***********************************************************************
!
!brief    Element-by-element implicit term for the tracer variable
!+           of the Kurganov Petrovna scheme.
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
!| A11,A12        |<--| ELEMENTS OF THE MATRIX
!| A13            |---|
!| A21            |---|
!| A22            |---|
!| A23            |---|
!| A31            |---|
!| A32            |---|
!| A33            |---|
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
!      USE BIEF, EX_MT72BB => MT72BB # /!\ PUT THIS BACK AS INTERFACE
!
      USE BIEF
!      USE DECLARATIONS_TELEMAC,   ONLY: KNEU
!      USE DECLARATIONS_TELEMAC2D, ONLY: MESH,LIMTRA
!      USE DECLARATIONS_TELEMAC2D, ONLY: MESH
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELMAX,NELEM
!
      CHARACTER(LEN=1), INTENT(INOUT) :: TDIA,TEXT
      CHARACTER(LEN=16), INTENT(IN) :: FORMUL
!
      DOUBLE PRECISION, INTENT(INOUT) :: A11(*),A12(*),A13(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A21(*),A22(*),A23(*)
      DOUBLE PRECISION, INTENT(INOUT) :: A31(*),A32(*),A33(*)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*)
!
!     STRUCTURE OF U,V
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DECLARATIONS SPECIFIC TO THIS SUBROUTINE
!
      INTEGER :: IELEM,IP,P1,P2,P3
      DOUBLE PRECISION :: X1,Y1,X2,Y2,X3,Y3, XM,YM, XC,YC
      DOUBLE PRECISION :: NX,NY,MODN,UM,VM,UdotN
      DOUBLE PRECISION :: AM,AP,dA11,dA12
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!-----------------------------------------------------------------------
      IF(SU%ELM.NE.11) THEN
         WRITE(LU,*) 'MT72BB: ARGUMENT U SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF(SV%ELM.NE.11) THEN
         WRITE(LU,*) 'MT72BB: ARGUMENT V SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
         CALL PLANTE(1)
         STOP
      END IF
!
! ----------------------------------------------------------------------
!
!     INITIALISE ELEMENT MATRICES TO ZERO
!
      CALL OV('X=C     ',A11,A11,A11,0.D0,NELEM)
      CALL OV('X=C     ',A12,A12,A12,0.D0,NELEM)
      CALL OV('X=C     ',A13,A13,A13,0.D0,NELEM)
      CALL OV('X=C     ',A21,A21,A21,0.D0,NELEM)
      CALL OV('X=C     ',A22,A22,A22,0.D0,NELEM)
      CALL OV('X=C     ',A23,A23,A23,0.D0,NELEM)
      CALL OV('X=C     ',A31,A31,A31,0.D0,NELEM)
      CALL OV('X=C     ',A32,A32,A32,0.D0,NELEM)
      CALL OV('X=C     ',A33,A33,A33,0.D0,NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
! @note  This part is fully implicit, with no multiplication by TETAT
!
!     LOOP THROUGH BOUNDRY SEGMENTS
      DO IP = 1,MESH%NPTFR
! ----------------------------------------------------------------------
         P1 = MESH%NBOR%I(IP)
         P2 = MESH%NBOR%I(MESH%KP1BOR%I(IP))
         ! (P1,P2) is an open boundary iff LIMTRA != KNEU
!         IF (LIMTRA%I(IP).NE.KNEU .AND. 
!     *       LIMTRA%I(MESH%KP1BOR%I(IP)).NE.KNEU) THEN
            ! Find outward normal 
            ! Warning: Boundary may not be numbered anticlockwise
            !          instead, we need to check which side 
            !          the boundary element is on.
            !          To check this, look at whether P1->P2 is CW or ACW
            IELEM = MESH%NELBOR%I(IP)
            IF( MOD(MESH%NULONE%I(IP+MESH%NPTFR),3) .EQ.
     *         MOD(MESH%NULONE%I(IP)+1,3) ) THEN
               ! ANTICLOCKWISE
               NX = 0.5d0*(MESH%Y%R(P2)-MESH%Y%R(P1))
               NY = 0.5d0*(MESH%X%R(P1)-MESH%X%R(P2))
            ELSE
               ! CLOCKWISE
               NX = 0.5d0*(MESH%Y%R(P1)-MESH%Y%R(P2))
               NY = 0.5d0*(MESH%X%R(P2)-MESH%X%R(P1))
            ENDIF
            MODN = SQRT(NX*NX+NY*NY)
            NX = NX/MODN
            NY = NY/MODN
            ! Find u.n at midpoint at adjoint mesh edge
            UM = ( U(P1)+U(P2) )/2.D0
            VM = ( V(P1)+V(P2) )/2.D0
            UdotN =  UM*NX+VM*NY
            IF( UdotN.GT.0.D0 ) THEN  ! Outflow - treat implicitly.
               dA11 = MODN*UdotN
               IF( MESH%NULONE%I(IP).EQ.1 ) THEN
                  A11(IELEM) = A11(IELEM) + dA11
                  A22(IELEM) = A22(IELEM) + dA11
               ELSEIF( MESH%NULONE%I(IP).EQ.2 ) THEN
                  A22(IELEM) = A22(IELEM) + dA11
                  A33(IELEM) = A33(IELEM) + dA11
               ELSE
                  A33(IELEM) = A33(IELEM) + dA11
                  A11(IELEM) = A11(IELEM) + dA11
               ENDIF
!           ELSE
!              Inflow - treat explicitly in VC72PP.
            ENDIF
!         ENDIF                  ! ....NE.KNEU
! ----------------------------------------------------------------------
      ENDDO                     ! IP = 1,MESH%NPTFR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually DT in context)
!
      CALL OV('X=CX    ',A11,A11,A11,XMUL,NELEM)
      CALL OV('X=CX    ',A12,A12,A12,XMUL,NELEM)
      CALL OV('X=CX    ',A13,A13,A13,XMUL,NELEM)
      CALL OV('X=CX    ',A21,A21,A21,XMUL,NELEM)
      CALL OV('X=CX    ',A22,A22,A22,XMUL,NELEM)
      CALL OV('X=CX    ',A23,A23,A23,XMUL,NELEM)
      CALL OV('X=CX    ',A31,A31,A31,XMUL,NELEM)
      CALL OV('X=CX    ',A32,A32,A32,XMUL,NELEM)
      CALL OV('X=CX    ',A33,A33,A33,XMUL,NELEM)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RETURN
      END
