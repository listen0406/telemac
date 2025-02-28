!                   ******************
                    SUBROUTINE VC13PP3
!                   ******************
!
     &(XMUL,SF,F,X,Y,Z,SURFAC,
     & IKLE1,IKLE2,IKLE3,NELEM3,NPLAN,NELMAX,
     & NPOIN2,W1,W2,W3,ICOORD)
!
!***********************************************************************
! BIEF   V6P3                                   21/08/2010
!***********************************************************************
!
!brief    COMPUTES THE FOLLOWING VECTOR IN FINITE ELEMENTS:
!code
!+   (EXAMPLE OF THE X COMPONENT, WHICH CORRESPONDS TO ICOORD=1)
!+
!+                       /            DF
!+    VEC(I)  =  XMUL   /     ( P  *( --  )) D(OMEGA)
!+                     /OMEGA    I    DX
!+
!+    P   IS A LINEAR BASE
!+     I
!+
!+    F IS A VECTOR OF TYPE P1 OR OTHER
!
!note     IMPORTANT : IF F IS OF TYPE P0, THE RESULT IS 0.
!+                     HERE, IF F IS P0, IT REALLY MEANS THAT F IS
!+                     P1, BUT GIVEN BY ELEMENTS.
!+                     THE SIZE OF F SHOULD THEN BE : F(NELMAX,3).
!
!warning  THE JACOBIAN MUST BE POSITIVE
!warning  THE RESULT IS IN W IN NOT ASSEMBLED FORM - REAL MESH
!
!urgent warning. A very weird trick is used with respect to the array sizes
! normally the size of W is 6*NELEM2*(NPLAN-1)
!Now the size of W is 3*NELEM2*(NPLAN). THis is less than the original size 
! (such that no segfaults can occur) provided that NPLAN<2, which is always THEN
! in TELEMAC-3D.
 

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| F              |-->| FUNCTION USED IN THE VECTOR FORMULA
!| ICOORD         |-->| 1: DERIVATIVE ALONG X, 2: ALONG Y
!| IKLE1          |-->| FIRST POINT OF PRISMS
!| IKLE2          |-->| SECOND POINT OF PRISMS
!| IKLE3          |-->| THIRD POINT OF PRISMS

!| NELEM          |-->| NUMBER OF ELEMENTS
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS
!| SF             |-->| BIEF_OBJ STRUCTURE OF F
!| SURFAC         |-->| AREA OF TRIANGLES
!| W1             |<--| RESULT IN NON ASSEMBLED FORM
!| W2             |<--| RESULT IN NON ASSEMBLED FORM
!| W3             |<--| RESULT IN NON ASSEMBLED FORM

!| X              |-->| ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!| XMUL           |-->| MULTIPLICATION COEFFICIENT
!| Y              |-->| ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, EX_VC13PP3 => VC13PP3
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM3,NELMAX,ICOORD,NPLAN,NPOIN2
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX),IKLE3(NELMAX)

!                                                               NPOIN
      DOUBLE PRECISION, INTENT(IN) :: X(NELMAX,6),Y(NELMAX,6),Z(*)
      DOUBLE PRECISION, INTENT(IN) :: SURFAC(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) ::W1(NELEM3),W2(NELEM3),W3(NELEM3)
      DOUBLE PRECISION, INTENT(IN) :: XMUL
!
!     STRUCTURE OF F AND REAL DATA
!
      TYPE(BIEF_OBJ), INTENT(IN) :: SF
      DOUBLE PRECISION, INTENT(IN) :: F(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION XS6,F1,F2,F3
      DOUBLE PRECISION X2,X3,Y2,Y3,DZ,TMP
      INTEGER I1,I2,I3,IPL1,IPL2,IPL3,II,IELEM,IELMF,NELEM2,IPLAN
!
      INTRINSIC MAX,MIN
!
!-----------------------------------------------------------------------
!
      XS6  = XMUL/6.D0
!
!-----------------------------------------------------------------------
!
      IELMF=SF%ELM
      NELEM2 = NELEM3/NPLAN
!
!=======================================================================
!
!     F IS LINEAR
!
      IF(IELMF.EQ.41) THEN
!
      IF(ICOORD.EQ.1) THEN
!
!-----------------------------------------------------------------------
!
!  DERIVATIVE WRT X
!
      DO IELEM = 1 , NELEM2
!
        I1 = IKLE1(IELEM)
        I2 = IKLE2(IELEM)
        I3 = IKLE3(IELEM)
        IPL3 = NPOIN2
  !
        F1 = F(I1)
        F2 = F(I2)
        F3 = F(I3)

        Y2  =  Y(IELEM,2)
        Y3  =  Y(IELEM,3)
  !
        DZ  =  0.5D0*((Z(I1+IPL3)+Z(I2+IPL3)+Z(I3+IPL3)) - 
     &          (Z(I1)+Z(I2)+Z(I3)))

        TMP = (Y2*(F1-F3) + Y3*(F2-F1))*XS6*DZ*SURFAC(IELEM)
        W1(IELEM) = TMP
        W2(IELEM) = TMP
        W3(IELEM) = TMP
      ENDDO  
      !middle layers
      DO IPLAN = 2,NPLAN-1
        DO IELEM = 1 , NELEM2
!
        I1 = IKLE1(IELEM)
        I2 = IKLE2(IELEM)
        I3 = IKLE3(IELEM)
        IPL1 = (IPLAN-2)*NPOIN2
        IPL2 = (IPLAN-1)*NPOIN2
        IPL3 = (IPLAN)  *NPOIN2
!
        F1 = F(I1+IPL2)
        F2 = F(I2+IPL2)
        F3 = F(I3+IPL2)

        Y2  =  Y(IELEM,2)
        Y3  =  Y(IELEM,3)
!
        DZ  =  (Z(I1+IPL3)+Z(I2+IPL3)+Z(I3+IPL3)) - 
     &          (Z(I1+IPL1)+Z(I2+IPL1)+Z(I3+IPL1)) 

        TMP = (Y2*(F1-F3) + Y3*(F2-F1))*XS6*DZ*SURFAC(IELEM)
        II = IELEM+(IPLAN-1)*NELEM2
        W1(II) = TMP
        W2(II) = TMP
        W3(II) = TMP

        ENDDO  ! IELEM 
      ENDDO 
      !top plane
      DO IELEM = 1 , NELEM2
!
        I1 = IKLE1(IELEM)
        I2 = IKLE2(IELEM)
        I3 = IKLE3(IELEM)
        IPL1 = (NPLAN-2)*NPOIN2
        IPL2 = (NPLAN-1)  *NPOIN2
  !
        F1 = F(I1+IPL2)
        F2 = F(I2+IPL2)
        F3 = F(I3+IPL2)

        Y2  =  Y(IELEM,2)
        Y3  =  Y(IELEM,3)

  !
        DZ  =  0.5D0*((Z(I1+IPL2)+Z(I2+IPL2)+Z(I3+IPL2)) - 
     &          (Z(I1+IPL1)+Z(I2+IPL1)+Z(I3+IPL1)))

        TMP = (Y2*(F1-F3) + Y3*(F2-F1))*XS6*DZ*SURFAC(IELEM)
        II = IELEM+(NPLAN-1)*NELEM2
        W1(II) = TMP
        W2(II) = TMP
        W3(II) = TMP

      ENDDO 
!
      ELSEIF(ICOORD.EQ.2) THEN
!
!-----------------------------------------------------------------------
!
!  DERIVATIVE WRT Y
!
      !bottom plane
      DO IELEM = 1 , NELEM2
!
        I1 = IKLE1(IELEM)
        I2 = IKLE2(IELEM)
        I3 = IKLE3(IELEM)
        IPL3 = NPOIN2
  !
        F1 = F(I1)
        F2 = F(I2)
        F3 = F(I3)

        X2  =  X(IELEM,2)
        X3  =  X(IELEM,3)
  !
        DZ  =  0.5D0*((Z(I1+IPL3)+Z(I2+IPL3)+Z(I3+IPL3)) - 
     &          (Z(I1)+Z(I2)+Z(I3)))

        TMP = (X2*(F3-F1) + X3*(F1-F2))*XS6*DZ*SURFAC(IELEM)
        W1(IELEM) = TMP
        W2(IELEM) = TMP
        W3(IELEM) = TMP

      ENDDO  
      !middle layers
      DO IPLAN = 2,NPLAN-1
        DO IELEM = 1 , NELEM2
!
        I1 = IKLE1(IELEM)
        I2 = IKLE2(IELEM)
        I3 = IKLE3(IELEM)
        IPL1 = (IPLAN-2)*NPOIN2
        IPL2 = (IPLAN-1)*NPOIN2
        IPL3 = (IPLAN)  *NPOIN2
!
        F1 = F(I1+IPL2)
        F2 = F(I2+IPL2)
        F3 = F(I3+IPL2)

        X2  =  X(IELEM,2)
        X3  =  X(IELEM,3)
!
        DZ  =  (Z(I1+IPL3)+Z(I2+IPL3)+Z(I3+IPL3)) - 
     &          (Z(I1+IPL1)+Z(I2+IPL1)+Z(I3+IPL1)) 

        TMP = (X2*(F3-F1) + X3*(F1-F2))*XS6*DZ*SURFAC(IELEM)
        II = IELEM+(IPLAN-1)*NELEM2
        W1(II) = TMP
        W2(II) = TMP
        W3(II) = TMP

        ENDDO  ! IELEM 
      ENDDO 
      !top plane
      DO IELEM = 1 , NELEM2
!
        I1 = IKLE1(IELEM)
        I2 = IKLE2(IELEM)
        I3 = IKLE3(IELEM)
        IPL1 = (NPLAN-2)*NPOIN2
        IPL2 = (NPLAN-1)  *NPOIN2
  !
        F1 = F(I1+IPL2)
        F2 = F(I2+IPL2)
        F3 = F(I3+IPL2)

        X2  =  X(IELEM,2)
        X3  =  X(IELEM,3)
  !
        DZ  =  0.5D0*((Z(I1+IPL2)+Z(I2+IPL2)+Z(I3+IPL2)) - 
     &          (Z(I1+IPL1)+Z(I2+IPL1)+Z(I3+IPL1)))

        TMP = (X2*(F3-F1) + X3*(F1-F2))*XS6*DZ*SURFAC(IELEM)
        II = IELEM+(NPLAN-1)*NELEM2
        W1(II) = TMP
        W2(II) = TMP
        W3(II) = TMP

      ENDDO      
      
!
!-----------------------------------------------------------------------
!
     
      ELSE
!
!-----------------------------------------------------------------------
!
        WRITE(LU,201) ICOORD
201     FORMAT(1X,'VC13PP (BIEF) : IMPOSSIBLE COMPONENT ',
     &            1I6,' CHECK ICOORD')
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!=======================================================================
!
      ELSE
!
!=======================================================================
!
        WRITE(LU,102) IELMF,SF%NAME
102     FORMAT(1X,'VC13PP (BIEF) :',/,
     &         1X,'DISCRETISATION OF F : ',1I6,' NOT IMPLEMENTED',/,
     &         1X,'REAL NAME OF F: ',A6)
        CALL PLANTE(1)
        STOP
!
      ENDIF


!
!=======================================================================
!
      RETURN
      END
