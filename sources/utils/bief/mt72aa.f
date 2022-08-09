!                    *****************
                     SUBROUTINE MT72AA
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
!      USE BIEF, EX_MT72AA => MT72AA # /!\ PUT THIS BACK AS INTERFACE
!
      USE BIEF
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
!     STRUCTURE OF SAREA AND U,V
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
         WRITE(LU,*) 'MT72AA: ARGUMENT F SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SU%ELM
         CALL PLANTE(1)
         STOP
      END IF
      IF(SV%ELM.NE.11) THEN
         WRITE(LU,*) 'MT72AA: ARGUMENT G SHOULD HAVE DISCRETISATION 11'
         WRITE(LU,*) '        BUT HAS DISCRETISATION ',SV%ELM
         CALL PLANTE(1)
         STOP
      END IF
!
! ----------------------------------------------------------------------
!
!     INITIALISE UNASSEMBLED ELEMENT MATRICES TO ZERO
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
!
!     LOOP THROUGH ELEMENTS
      DO IELEM = 1,NELEM
!-----------------------------------------------------------------------
! TODO: IT WOULD BE NICE TO HAVE ACCESS TO SOME OF THE SEGMENT VARIABLES
!       EVEN THOUGH THIS IS OR EBE STORAGE, FOR INSTANCE USE OF:
!       - ELTSEG(IELEM,IP=1,3) => ISEG
!       - VNOIN(1,ISEG) and VNOIN(2,ISEG) => NORMAL
!
!        LOOP THROUGH THE (3) EDGES OF ELEMENT
         DO IP = 1,3
            ! The first two nodes define the segment considered
            P1 = MESH%IKLE%I(IELEM+MOD(IP-1,3)*NELEM) ! start of edge
            P2 = MESH%IKLE%I(IELEM+MOD(IP,3)*NELEM)   ! end of edge
            P3 = MESH%IKLE%I(IELEM+MOD(IP+1,3)*NELEM) ! other node 
            X1 = MESH%X%R(P1)
            X2 = MESH%X%R(P2)
            X3 = MESH%X%R(P3)
            Y1 = MESH%Y%R(P1)
            Y2 = MESH%Y%R(P2)
            Y3 = MESH%Y%R(P3)
            ! Centroid (XC,YC) and length and midpoint for flux
            XC = ( X1+X2+X3 )/3.D0
            YC = ( Y1+Y2+Y3 )/3.D0
            XM = ( 5*X1+5*X2+2*X3 )/12.D0
            YM = ( 5*Y1+5*Y2+2*Y3 )/12.D0
            ! direction of the orthogonal to edge M->C
            ! (Remember that triangle vertices are indexed ACW)
            NX   = 2*( YC-YM )
            NY   = 2*( XM-XC )
            MODN = SQRT( NX*NX+NY*NY )
            NX   = NX/MODN
            NY   = NY/MODN
            ! Calculate u+/u- at the middle of flow-through edge
!      /!\ investigate impact of UM+(UM)'/2, etc.
!            UM = U(P1) !+ gradients
!            VM = V(P1) !+ gradients
!            UP = U(P2) !- gradients
!            VP = V(P2) !- gradients
!            AM = SQRT( MIN( 0.D0, MIN( UM*DX+VM*DY, UP*DX+VP*DY ) ) )
!            AM = SQRT( MAX( 0.D0, MAX( UM*DX+VM*DY, UP*DX+VP*DY ) ) )
            ! Calculate propagation properties a+/a- projected on edge
            UM = ( 5*U(P1)+5*U(P2)+2*U(P3) )/12.D0
            VM = ( 5*V(P1)+5*V(P2)+2*V(P3) )/12.D0
            UdotN = UM*NX+VM*NY
            AM = MIN( UdotN,0.D0 )
            AP = MAX( UdotN,0.D0 )
            ! Calculate contribution to element matrices
            IF( ABS(AP-AM).GT.1.e-15 ) THEN
               dA11 = MODN*( AP*( UdotN-AM ) )/( AP-AM )
               dA12 = -MODN*( AM*( UdotN-AP ) )/( AP-AM )
            ELSE
               dA11 = 0.D0 !( F(P1)+F(P2) )/2.D0  !/!\ F1 ?
               dA12 = 0.D0 !( F(P1)+F(P2) )/2.D0  !/!\ F1 ?
            ENDIF
            ! Update the element matrix accordingly
            ! Use conservative from to find (dA21=-dA11, dA22=-dA12)
            ! and remember to divide by AREA
            IF( IP.EQ.1 ) THEN
               A11(IELEM) = A11(IELEM) + dA11
               A12(IELEM) = A12(IELEM) + dA12
               A21(IELEM) = A21(IELEM) - dA11
               A22(IELEM) = A22(IELEM) - dA12
            ELSEIF( IP.EQ.2 ) THEN
               A22(IELEM) = A22(IELEM) + dA11
               A23(IELEM) = A23(IELEM) + dA12
               A32(IELEM) = A32(IELEM) - dA11
               A33(IELEM) = A33(IELEM) - dA12
            ELSE 
               A33(IELEM) = A33(IELEM) + dA11
               A31(IELEM) = A31(IELEM) + dA12
               A13(IELEM) = A13(IELEM) - dA11
               A11(IELEM) = A11(IELEM) - dA12
            ENDIF
         ENDDO                 ! IP = 1,3
! ----------------------------------------------------------------------
      ENDDO                    ! IELEM = 1,NELEM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     MULTIPLY EVERYTHING BY XMUL (usually DT*TETAT in context)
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
