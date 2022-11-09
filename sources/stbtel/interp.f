!                       *****************
                        SUBROUTINE INTERP
!                       *****************
!
     &(XINIT , YINIT , IKINIT , NPINIT , NEINIT ,
     & X , Y , NPOIN , NPMAX , SHP , ELT)
!
!***********************************************************************
! STBTEL  V5P2
!***********************************************************************
!
!brief    Interpolating bathymetry onto the mesh
!
!history  J.C. GALLAND (LNH)
!+        24/04/91
!+        V5P2
!+   Creation of the subroutine.
!
!history  P LANG (SOGREAH)
!+        09/11/94
!+        V5P5
!+   Modification
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y         | -->| MESH COORDINATES
!| ZF          |<-- | BOTTOM VALUES
!| XRELV,YRELV | -->| BATHYMETRIC COORDINATES
!| ZRELV       | -->| BATHYMETRIC VALUES
!| NBAT        | -->| NUMBER OF BATHYMETRIC VALUES
!| NBOR        | -->| NUMBERING OF THE BOUNDARY NODES
!| NPTFR       | -->| NUMBER OF BOUNDARY NODES
!| NFOND       | -->| LOGICAL UNITS OF BATHYMETRIC FILES
!| NBFOND      | -->| NUMBER OF BATHYMETRIC FILES (5 MAXI)
!| FOND        | -->| NAMES OF THE BATHYMETRIC FILES
!| DM          | -->| MINIMUM DISTANCE TO THE DOAMIN BORDER FOR
!|             |    | THE BATHYMETRIC INTERPOLATION
!| FONTRI      | -->| WHETHER BATHYMETRIC VALUES ARE IN TRIGRID
!| CORTRI      | -->| CORRECTION OF BATHYMETRIC VALUE FOR TRIGRID
!| MESH        | -->| MESH
!| NDP         | -->| NUMBER OF NODE PER ELEMENT
!| NPOIN       | -->| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM       | -->| TOTAL NUMBER OF ELEMENTS IN THE MESH
!| NPMAX       | -->| ACTUAL SIWE OF THE X AND Y ARRAYS
!|             |    | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX      | -->| ACTUAL SIZE OF THE ARRAYS TO DO WITH ELEMENTS
!|             |    | (NELMAX = NELEM + 0.2*NELEM)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NPINIT, NEINIT, NPOIN,NPMAX
      DOUBLE PRECISION, INTENT(IN) :: XINIT(NPINIT) , YINIT(NPINIT)
      INTEGER, INTENT(IN) :: IKINIT(NEINIT,3)
      INTEGER, INTENT(INOUT) :: ELT(NPMAX)
      DOUBLE PRECISION, INTENT(IN) :: X(NPMAX) , Y(NPMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHP(NPMAX,3)
!
      INTEGER IELEM , JELEM , IPOIN
      DOUBLE PRECISION XP,YP,A1,A2,A3,C1,C2,X1,X2,X3,Y1,Y2,Y3
!
!=======================================================================
!
      WRITE(LU,4)
!
4     FORMAT(//,1X,'DATA INTERPOLATION',/,
     &          1X,'------------------',/)
!
      DO IPOIN = 1,NPOIN
!
        XP = X(IPOIN)
        YP = Y(IPOIN)
        C1 = -999999.D0
!
        DO IELEM = 1,NEINIT
          X1 = XINIT(IKINIT(IELEM,1))
          X2 = XINIT(IKINIT(IELEM,2))
          X3 = XINIT(IKINIT(IELEM,3))
          Y1 = YINIT(IKINIT(IELEM,1))
          Y2 = YINIT(IKINIT(IELEM,2))
          Y3 = YINIT(IKINIT(IELEM,3))
          A1 = (X3-X2)*(YP-Y2) - (Y3-Y2)*(XP-X2)
          A2 = (X1-X3)*(YP-Y3) - (Y1-Y3)*(XP-X3)
          A3 = (X2-X1)*(YP-Y1) - (Y2-Y1)*(XP-X1)
          IF (A1.GE.0.AND.A2.GE.0.AND.A3.GE.0) GOTO 30
          C2 = MIN(A1,A2,A3) / ((X3-X2)*(Y1-Y2)-(Y3-Y2)*(X1-X2))
          IF (C2.GT.C1) THEN
            C1 = C2
            JELEM = IELEM
          ENDIF
        ENDDO
!
        WRITE(LU,*) 'EXTRAPOLATION REQUIRED FOR ',
     &              'THE NODE :',IPOIN
        IELEM = JELEM
        X1 = XINIT(IKINIT(IELEM,1))
        X2 = XINIT(IKINIT(IELEM,2))
        X3 = XINIT(IKINIT(IELEM,3))
        Y1 = YINIT(IKINIT(IELEM,1))
        Y2 = YINIT(IKINIT(IELEM,2))
        Y3 = YINIT(IKINIT(IELEM,3))
        A1 = (X3-X2)*(YP-Y2) - (Y3-Y2)*(XP-X2)
        A2 = (X1-X3)*(YP-Y3) - (Y1-Y3)*(XP-X3)
        A3 = (X2-X1)*(YP-Y1) - (Y2-Y1)*(XP-X1)
!
30      CONTINUE
        C1 = (X3-X2)*(Y1-Y2)-(Y3-Y2)*(X1-X2)
        SHP(IPOIN,1) = A1/C1
        SHP(IPOIN,2) = A2/C1
        SHP(IPOIN,3) = A3/C1
        ELT(IPOIN) = IELEM
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
