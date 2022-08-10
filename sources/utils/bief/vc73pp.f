!                    *****************
                     SUBROUTINE VC73PP
!                    *****************
!
     &( XMUL,SF,SAREA,SU,SV,F,AREA,U,V,
     &  NELEM,NELMAX,MESH,W1,W2,W3)
!
!***********************************************************************
! BIEF   V6P2                                   11/11/2011
!***********************************************************************
!
!brief    Non-assembled explicit term in front of the tracer gradient
!+           of the Kurganov Petrovna scheme.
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
!| SURFAC         |-->| ELEMENT'S AREA
!| W2             |---|
!| W3             |---|
!| XMUL           |-->| MULTIPLICATION FACTOR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC,   ONLY : KNEU
      USE DECLARATIONS_TELEMAC2D, ONLY : LIMTRA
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
!     STRUCTURES OF F, G, H, U, V AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SF,SAREA,SU,SV
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      DOUBLE PRECISION, INTENT(IN) :: F(*),U(*),V(*),AREA(*)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IELEM,IP,P1,P2,P3
      DOUBLE PRECISION :: XP(3),YP(3),X1,X2,X3,Y1,Y2,Y3
      DOUBLE PRECISION :: XM,YM,XC,YC,XCS,YCS,PARTAREA
      DOUBLE PRECISION :: NX,NY,MODN,AM,AP,UM,VM,UdotN,MOD1,MOD2
      DOUBLE PRECISION :: DX2,DX3,DY2,DY3,DF1,DF2,dW
!
!-----------------------------------------------------------------------
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!     LIKEWISE F=dFdx, G=dFdy
!-----------------------------------------------------------------------
      IF( SF%ELM.NE.1 ) THEN
         WRITE(LU,*) 'VC73PP: ARGUMENT F SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SF%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SAREA%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC73PP: ARGUMENT AREA SHOULD HAVE DISCRETISATION'
         WRITE(LU,*) '        11 BUT HAS DISCRETISATION ',SAREA%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SU%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC73PP: ARGUMENT U SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      ENDIF
      IF( SV%ELM.NE.11 ) THEN
         WRITE(LU,*) 'VC73PP: ARGUMENT V SHOULD HAVE DISCRETISATION 11'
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
! @note  This part is fully explicit, with no multiplication by TETAT
!
!     LOOP THROUGH BOUNDARY SEGMENTS
      DO IP = 1,MESH%NPTFR
! ----------------------------------------------------------------------
         P1 = MESH%NBOR%I(IP)
         P2 = MESH%NBOR%I(MESH%KP1BOR%I(IP))
         ! (P1,P2) is an open boundary if LIMTRA != KNEU
         IF( LIMTRA%I(IP).NE.KNEU .AND. 
     *      LIMTRA%I(MESH%KP1BOR%I(IP)).NE.KNEU ) THEN
            ! Find outward normal 
            ! Warning: Boundary may not be numbered anticlockwise
            !          instead, we need to check which side 
            !          the boundary element is on.
            !          To check this, look at whether P1->P2 is CW or ACW
            IELEM = MESH%NELBOR%I(IP)
            IF( MOD(MESH%NULONE%I(IP+MESH%NPTFR),3) .EQ.
     *         MOD(MESH%NULONE%I(IP)+1,3) ) THEN
               ! ANTICLOCKWISE
               NX = ( MESH%Y%R(P2)-MESH%Y%R(P1) )/2.D0
               NY = ( MESH%X%R(P1)-MESH%X%R(P2) )/2.D0
            ELSE
               ! CLOCKWISE
               NX = ( MESH%Y%R(P1)-MESH%Y%R(P2) )/2.D0
               NY = ( MESH%X%R(P2)-MESH%X%R(P1) )/2.D0
            ENDIF
            MODN = SQRT(NX*NX+NY*NY)
            NX = NX/MODN
            NY = NY/MODN
            ! Find u.n at midpoint at adjoint mesh edge
            UM    = ( U(P1)+U(P2) )/2.D0
            VM    = ( V(P1)+V(P2) )/2.D0
            UdotN =  UM*NX+VM*NY
            IF( UdotN.GT.0.D0 ) THEN  ! Outflow - treat explicitely
!               XM = ( 3*MESH%X%R(P1)+MESH%X%R(P2) )/4.D0
!               YM = ( 3*MESH%Y%R(P1)+MESH%Y%R(P2) )/4.D0
!               DF1 = F(P1)*(XM-MESH%X%R(P1))*NX/2.D0 + 
!     &               G(P1)*(YM-MESH%Y%R(P1))*NY/2.D0
!               dW  = DF1*UdotN*MODN
               XM = ( MESH%X%R(P1)+MESH%X%R(P2) )/2.D0
               YM = ( MESH%Y%R(P1)+MESH%Y%R(P2) )/2.D0
               DF1 = 0.D0 !F(P1)*(XM-MESH%X%R(P1))*NX + 
!     &               G(P1)*(YM-MESH%Y%R(P1))*NY
               DF2 = 0.D0 !F(P2)*(XM-MESH%X%R(P2))*NX + 
!     &               G(P2)*(YM-MESH%Y%R(P2))*NY
               dW  = ( DF1 - DF2 )*UdotN*MODN
!               MOD1 = SQRT( (X1-XM)*(X1-XM) + (Y1-YM)*(Y1-YM) )
!               DF1 = MOD1*F(P1)*NX + MOD1*G(P1)*NY
!               dW  = DF1*UdotN*MODN/4.D0
               IF( MESH%NULONE%I(IP).EQ.1 ) THEN
                  W1(IELEM) = W1(IELEM) + dW/AREA(P1)
                  W2(IELEM) = W2(IELEM) + dW/AREA(P2)
               ELSEIF( MESH%NULONE%I(IP).EQ.2 ) THEN
                  W2(IELEM) = W2(IELEM) + dW/AREA(P1)
                  W3(IELEM) = W3(IELEM) + dW/AREA(P2)
               ELSE
                  W3(IELEM) = W3(IELEM) + dW/AREA(P1)
                  W1(IELEM) = W1(IELEM) + dW/AREA(P2)
               ENDIF
           ELSE
!              Inflow - treated explicitly elsewhere.
            ENDIF
         ENDIF
!----------------------------------------------------------------------
      ENDDO
!     End loop through boundary elements
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
!-----------------------------------------------------------------------
      RETURN
      END
