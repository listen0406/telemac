!                       **********************
                        SUBROUTINE FLU_ZOKAGOA
!                       **********************

     &(H1,H2,ZF1,ZF2,ETA1,ETA2,U1,U2,
     & V1,V2,XNN,YNN,FLXI,FLXJ,G)
!
!***********************************************************************
! TELEMAC 2D VERSION 6.3                                     06/02/2013
!***********************************************************************
!
!brief  COMPUTES ZOKAGOA FLUX AT THE INERNAL INTERFACES
!       REF.:"MODELING OF WETTING-DRYING TRANSITIONS IN FREE SURFACE FLOWS
!             OVER COMPLEX TOPOGRAPHIES" CMAME 199(2010) PP 2281-2304
!
!history  R. ATA (EDF-LNHE)
!+        06/01/2012
!+        V6P1
!+
!
!history  R. ATA (EDF-LNHE)
!+        06/02/2013
!+        V6P3
!+ remove unused variables
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|  EPS           |-->|  TOLERANCE FOR WATER DEPTH DIVISION
!|  ETA1,ETA2     |-->|  LEFT AND RIGHT FREE SURFACES
!|  FLXI,FLXJ     |<--|  RIGHT AND LEFT CONTRIBUTIONS TO THE FLUX
!|  G             |-->|  GRAVITY CONSTANT
!|  H1,H2         |-->|  LEFT AND RIGHT WATER DEPTHS
!|  U1,U2         |-->|  LEFT AND RIGHT VELOCITY X-COMPONENTS
!|  V1,V2         |-->|  LEFT AND RIGHT VELOCITY Y-COMPONENTS
!|  XNN,YNN       |-->|  X AND Y COMPONENTS OF THE OUTWARD UNIT NORMAL
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)    :: G,H1,H2,ETA1,ETA2,U1,U2
      DOUBLE PRECISION, INTENT(IN)    :: V1,V2,XNN,YNN,ZF1,ZF2
      DOUBLE PRECISION, INTENT(INOUT) :: FLXI(3),FLXJ(3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IVAR
!
      DOUBLE PRECISION GSUR2,ALPHA,FLUIJ_1,EPS,UI,UJ,VI,VJ
      DOUBLE PRECISION U_IJ,D_IJ,C_IJ,C_I,C_J,UI0,UJ0
      DOUBLE PRECISION FLUIJ_2I,FLUIJ_2J,FLUIJ_3,DIJS2,FLUIJ_20
      DOUBLE PRECISION FLUIJ_3I,FLUIJ_3J,FLUIJ_1I,FLUIJ_1J
      DOUBLE PRECISION HI,HJ,ETAI,ETAJ,ZFI,ZFJ
!
!-----------------------------------------------------------------------
!
      ALPHA=0.5D0
      EPS=1.E-6
      GSUR2=G/2.D0
!
!-----------------------------------------------------------------------
!
! VELOCITIES
!
      HI=H1
      HJ=H2
      UI=U1
      VI=V1
      UJ=U2
      VJ=V2
      ETAI=ETA1
      ETAJ=ETA2
      ZFI=ZF1
      ZFJ=ZF2
!
! ROTATION
!
      UI0 = UI
      UI  = XNN*UI0+YNN*VI
      VI  =-YNN*UI0+XNN*VI
!
      UJ0 = UJ
      UJ  = XNN*UJ0+YNN*VJ
      VJ  =-YNN*UJ0+XNN*VJ
!
!     WET DRY TRANSITION
!
      IF(ETAI.LT.ZFJ.AND.HJ.LE.EPS
     &   .AND.UI.GE.0.D0.AND.HI.GT.EPS) THEN
        ETAJ = ETAI
        ZFJ = ETAI
        HJ = 0.D0
        UJ = 0.D0
        VJ = 0.D0
      ELSEIF(ETAJ.LT.ZFI.AND.HI.LE.EPS
     &       .AND.UJ.LE.0.D0.AND.HJ.GT.EPS) THEN
        ETAI = ETAJ
        ZFI = ETAJ
        HI = 0.D0
        UI = 0.D0
        VI = 0.D0
      ENDIF
!
!     LET'S COMPUTE D_IJ
!
      U_IJ=0.5D0*(UI+UJ)
      C_IJ=SQRT(GSUR2*(HI+HJ))
      D_IJ=ALPHA*MAX(ABS(U_IJ-C_IJ),MAX(ABS(U_IJ),ABS(U_IJ+C_IJ)))
!
! CENTERED FLUX COMPUTATION
!
! ZOKAGOA FLUX
!
      FLUIJ_1 = 0.5D0*(HI*UI+HJ*UJ)
      FLUIJ_2I= 0.5D0*(HI*(UI*UI)+HJ*(UJ*UJ) +
     &          GSUR2*((ETAI*ETAI)+(ETAJ*ETAJ))-
     &          G*ZFI*(ETAI+ETAJ) )
      FLUIJ_2J= 0.5D0*(HI*(UI*UI)+HJ*(UJ*UJ) +
     &          GSUR2*((ETAI*ETAI)+(ETAJ*ETAJ))-
     &          G*ZFJ*(ETAI+ETAJ) )
      FLUIJ_3 = 0.5D0*(HI*UI*VI+HJ*UJ*VJ)
!
! UPWIND ADDING
!
      DIJS2=0.5D0*D_IJ
      FLUIJ_1I  = FLUIJ_1 - DIJS2*(ETAJ-ETAI)
      FLUIJ_1J  = FLUIJ_1 + DIJS2*(ETAJ-ETAI)
      FLUIJ_2I = FLUIJ_2I - DIJS2*(HJ*UJ-HI*UI)
      FLUIJ_2J = FLUIJ_2J + DIJS2*(HJ*UJ-HI*UI)
      FLUIJ_3I  = FLUIJ_3 - DIJS2*(HJ*VJ-HI*VI)
      FLUIJ_3J  = FLUIJ_3 + DIJS2*(HJ*VJ-HI*VI)
!
! INVERSE ROTATION
!
      FLUIJ_20  = FLUIJ_2I
      FLUIJ_2I  = XNN*FLUIJ_20-YNN*FLUIJ_3I
      FLUIJ_3I  = YNN*FLUIJ_20+XNN*FLUIJ_3I
!
      FLUIJ_20  = FLUIJ_2J
      FLUIJ_2J  = XNN*FLUIJ_20-YNN*FLUIJ_3J
      FLUIJ_3J  = YNN*FLUIJ_20+XNN*FLUIJ_3J
!
! FINAL FLUX
!
      FLXI(1) =  FLUIJ_1I
      FLXI(2) =  FLUIJ_2I
      FLXI(3) =  FLUIJ_3I
!
      FLXJ(1) =  FLUIJ_1J
      FLXJ(2) =  FLUIJ_2J
      FLXJ(3) =  FLUIJ_3J
!
!-----------------------------------------------------------------------
!
      RETURN
      END
