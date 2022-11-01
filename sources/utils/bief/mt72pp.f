!                    *****************
                     SUBROUTINE MT72PP
!                    *****************
!
     &( T,O,PPQ,
     &  XMUL,SU,SV,SW,U,V,W,
     &  NELEM,NELMAX,MESH2D,MESH3D,FORMUL,TDIA,TEXT)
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
!| SAREA          |-->| STRUCTURE OF FUNCTIONS AREA
!| AREA           |-->| AREA AROUND EACH NODE ('=MASBAS')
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
!      USE BIEF, EX_MT72PP => MT72PP # /!\ PUT THIS BACK AS INTERFACE
!
      USE BIEF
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
      INTEGER, INTENT(IN) :: PPQ(6,6)
      DOUBLE PRECISION, INTENT(INOUT) :: T(NELMAX,6),O(NELMAX,30)
!
      DOUBLE PRECISION, INTENT(IN) :: XMUL
      DOUBLE PRECISION, INTENT(IN) :: U(*),V(*),W(*)
!
!     STRUCTURE OF U,V
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SU,SV,SW
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH2D,MESH3D
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     DECLARATIONS SPECIFIC TO THIS SUBROUTINE
!
      INTEGER :: IELEM,IP,P1,P2,P4,P5,O1,O2,O4,O5,IETAGE, NETAGE
      integer :: ieleb3
      DOUBLE PRECISION :: X1,Y1,X2,Y2,X3,Y3, XM,YM, XC,YC
      DOUBLE PRECISION :: NX,NY,MODN,UM,VM,WM,UdotN,ZM
      DOUBLE PRECISION :: AM,AP,dA11,dA12
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THE DISCRETISATION OF THE INPUT FUNCTIONS
!     SHOULD HAVE U=UCONV AND V=VCONV DISCRETISED AS LINEAR TRIANGLES
!-----------------------------------------------------------------------
      IF(SU%ELM.NE.41) THEN
         WRITE(LU,*) 'MT72PP: ARGUMENT U SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF(SV%ELM.NE.41) THEN
         WRITE(LU,*) 'MT72PP: ARGUMENT V SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF(SW%ELM.NE.41) THEN
         WRITE(LU,*) 'MT72PP: ARGUMENT W SHOULD HAVE DISCRETISATION 41'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SW%ELM
         CALL PLANTE(1)
         STOP
      END IF
!
! ----------------------------------------------------------------------
!
!     INITIALISE ELEMENT MATRICES TO ZERO -- PRISMS
!
      DO IP = 1,6
         CALL OV( 'X=C     ' , T(1,IP) , O , O , 0.D0 , NELEM )
      ENDDO
      DO IP = 1,30
         CALL OV( 'X=C     ' , O(1,IP) , O , O , 0.D0 , NELEM )
      ENDDO
!
      NETAGE = MESH3D%NPTFR / MESH2D%NPTFR - 1
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
! @note  This part is fully implicit, with no multiplication by TETAT
!
!     LOOP THROUGH VERTICAL FACES OF BOUNDARY ELEMENTS
!
      DO IETAGE = 1,NETAGE
!-----------------------------------------------------------------------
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
         IF( UdotN.GT.0.D0 ) THEN  ! Outflow - treat implicitly.
            dA11 = UdotN * MODN * ZM / 2.D0
            IF( MESH2D%NULONE%I(IP).EQ.1 ) THEN
               T(IELEM,1) = T(IELEM,1) + dA11
               T(IELEM,2) = T(IELEM,2) + dA11
               T(IELEM,4) = T(IELEM,4) + dA11
               T(IELEM,5) = T(IELEM,5) + dA11
            ELSEIF( MESH2D%NULONE%I(IP).EQ.2 ) THEN
               T(IELEM,2) = T(IELEM,2) + dA11
               T(IELEM,3) = T(IELEM,3) + dA11
               T(IELEM,5) = T(IELEM,5) + dA11
               T(IELEM,6) = T(IELEM,6) + dA11
            ELSE
               T(IELEM,3) = T(IELEM,3) + dA11
               T(IELEM,1) = T(IELEM,1) + dA11
               T(IELEM,6) = T(IELEM,6) + dA11
               T(IELEM,4) = T(IELEM,4) + dA11
            ENDIF
!        ELSE
!           Inflow - treat explicitly in VC72PP.
         ENDIF
! ----------------------------------------------------------------------
      ENDDO                     ! IP = 1,MESH%NELEB
      ENDDO                     ! IETAGE = 1,NETAGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually DT in context)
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
