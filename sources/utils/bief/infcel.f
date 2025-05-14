!                   *****************
                    SUBROUTINE INFCEL
!                   *****************
!
     &(XX,YY,NUBO,VNOIN,NPOIN,NSEG,CMI,AIRST,
     & GLOSEG,COORD_G,NPTFR,NBOR,KNOLG,FRIN,NACHB)
!
!***********************************************************************
! BIEF   V6P3                                   21/12/20112
!***********************************************************************
!
!brief     REPLACE  OLD INFCEL: NOW COMMON NUBO (GLOSEG) WITH FE
!          COMPUTES  CMI, AIRST AND NORMALS (VNOIN)
!
!history
!+        18/06/03
!+        V5P4
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history R. ATA (EDF R&D - LNHE)
!+        21/01/2013
!+        V6P3
!+   rewritten for new data structure of finite volumes
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFAPAR         |-->| IFAPAR(1:3,IELEM)=PROCESSOR NUMBERS BEHIND THE
!|                |   | 3 ELEMENT EDGES  (NUMBERS FROM 0 TO NCSIZE-1)
!|                |   | IFAPAR(4:6,IELEM): -LOCAL- ELEMENT NUMBERS
!|                |   | BEHIND THE 3 EDGES
!| AIRST          |<--| AREAS OF SUB-TRIANGLES IG1G2
!| CMI            |<--| COORDINATES OF MID-INTERFACE POINTS
!| INDPU          |-->| INDEX TABLE : IF 0: NOT AN INTERFACE POINT
!|                |   |               IF NOT 0: ADDRESS IN THE LIST
!|                |   |               OF BOUNDARY POINTS.
!| IFABOR         |-->| IFABOR(IEL,I) IS THE ELEMENT BEHIND THE EDGE I OF
!|                |---|  ELEMENT IEL, OTHERWISE
!|                |---|     IFABOR(IEL,I) = -2 : THIS IS INTERFACE EDGE
!|                |---|     IFABOR(IEL,I) = 0  : THIS IS BOUNDARY EDGE
!|                |---|     IFABOR(IEL,I) = -1 : THIS IS LIQUID BOUNDARY EDGE
!| KNOLG          |-->| CONVERSION FROM LOCAL TO GLOBAL NUMEBEING
!| KP1BOR         |<--| NUMBER OF FOLLOWING AND PRECEDING NODE OF BOUNDARY POINT K.
!| MESH           |-- | MESH STRUCTURE
!| NB_NEIGHB_SEG  |-->| NUMBER OF NEIGHBOURING SUB-DOMAINS (FOR EDGES)
!| NPOIN          |-->| NUMBER OF POINTS
!| NSEG           |-->| NUMBER OF SEGMENTS
!| NUBO           |<--| FIRST AND SECOND POINT OF SEGMENTS (GLOSEG ?)
!| VNOIN          |<--| NORMAL TO THE INTERFACE
!|                |   | (2 FIRST COMPONENTS) AND
!|                |   | SEGMENT LENGTH (3RD COMPONENT)
!| XX             |-->| ABSCISSAE OF POINTS IN THE MESH
!| YY             |-->| ORDINATES OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      IMPLICIT  NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NSEG,NPOIN,NPTFR
!     TO REPLACE IN NEXT RELEASE
      INTEGER, INTENT(INOUT)          :: NUBO(2,NSEG),FRIN(NSEG)
      INTEGER, INTENT(IN)             :: GLOSEG(NSEG,2)
      INTEGER, INTENT(IN)             :: NACHB(NBMAXNSHARE,NPTIR)
      DOUBLE PRECISION, INTENT(IN)    :: XX(NPOIN),YY(NPOIN),CMI(2,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: VNOIN(3,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: AIRST(2,*)
      DOUBLE PRECISION, INTENT(IN)    :: COORD_G(NSEG,4)
      INTEGER, INTENT(IN)             :: NBOR(NPTFR),KNOLG(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL I1,I2,IS_INTERFACE,IS_BOUNDARY1,IS_BOUNDARY2
      LOGICAL IS_INTERFACE1,IS_INTERFACE2
      INTEGER NB1,NB2,ISEG,FACT,J,IG1,IG2
      DOUBLE PRECISION,PARAMETER :: EPS= 1.D-14
      DOUBLE PRECISION X1,Y1,X2,Y2,RNORM,XGG,YGG,XG1,YG1,XG2,YG2
!
      INTRINSIC ABS,SQRT
!
!-----------------------------------------------------------------------
!
!-----------------
! 1. INITIALISES
!-----------------
!
      DO ISEG = 1 , NSEG
        VNOIN(1,ISEG) = 0.D0
        VNOIN(2,ISEG) = 0.D0
        VNOIN(3,ISEG) = 0.D0
        FRIN(ISEG) = 0
      ENDDO
!
!-----------------
! 2. MAIN LOOP
!-----------------
!
      DO ISEG = 1, NSEG
        FACT=1
!       LET S RECUPERATE NODE NUMBERS
        NB1 = GLOSEG(ISEG,1)
        NB2 = GLOSEG(ISEG,2)
!       TO REMOVE REDUNDANT
        NUBO(1,ISEG) = NB1
        NUBO(2,ISEG) = NB2
!       THEIR COORDINATES
        X1 = XX(NB1)
        Y1 = YY(NB1)
        X2 = XX(NB2)
        Y2 = YY(NB2)
!       CENTER OF GRAVITY OF NEIGHBORING ELEMENTS
        XG1 = COORD_G(ISEG,1)
        YG1 = COORD_G(ISEG,2)
        XG2 = COORD_G(ISEG,3)
        YG2 = COORD_G(ISEG,4)
        I1 = .FALSE.
        I2 = .FALSE.
        DO J = 1,NPTFR
          IF(NB1.EQ.NBOR(J)) I1 = .TRUE.
          IF(NB2.EQ.NBOR(J)) I2 = .TRUE.
        ENDDO
        IF(I1.AND.I2) THEN
          IF(ABS(XG1).LT.EPS.AND.ABS(YG1).LT.EPS)THEN   !BOUNDARY SEGMENT (TO IMPROVE THE TEST!!!)
            XG1=CMI(1,ISEG)                   ! THIS CASE COULD REALLY HAPPEN ?!
            YG1=CMI(2,ISEG)
          ELSEIF(ABS(XG2).LT.EPS.AND.ABS(YG2).LT.EPS)THEN
            XG2=CMI(1,ISEG)
            YG2=CMI(2,ISEG)
          ENDIF
        ENDIF
!       SURFACE OF TRIANGLES (NB1,G1,G2) AND (NB2,G1,G2)
        AIRST(1,ISEG)=0.5D0*ABS((X1-XG1)*(Y1-YG2)-
     &                          (Y1-YG1)*(X1-XG2))
        AIRST(2,ISEG)=0.5D0*ABS((X2-XG1)*(Y2-YG2)-
     &                          (Y2-YG1)*(X2-XG2))
!       NORMAL VECTORS TO INTERFACES AND THEIR LENGHT
        XGG = XG1-XG2
        YGG = YG1-YG2
        RNORM=SQRT(XGG**2+YGG**2)
        IF(RNORM.GT.EPS) THEN
          IF(NCSIZE.GT.1) THEN
            IG1=KNOLG(NB1)
            IG2=KNOLG(NB2)
          ELSE
            IG1=NB1
            IG2=NB2
          ENDIF
          IF(IG1.GT.IG2) FACT=-FACT
          VNOIN(1,ISEG) =  FACT*YGG/RNORM
          VNOIN(2,ISEG) = -FACT*XGG/RNORM
          VNOIN(3,ISEG) = RNORM
        ELSE
          WRITE(LU,*)'**************************************'
          WRITE(LU,*)'INFCEL: INTERFACE LENGTH NIL',RNORM
          WRITE(LU,*)'FOR SEGMENT',ISEG
          WRITE(LU,*)'WITH GLOBAL NODES',NB1,NB2
          WRITE(LU,*)'**************************************'
          CALL PLANTE(1)
          STOP
        ENDIF
        IF(NCSIZE.GT.1) THEN
          IS_INTERFACE1 = .FALSE.
          IS_INTERFACE2 = .FALSE.
          IS_BOUNDARY1 = .FALSE.
          IS_BOUNDARY2 = .FALSE.
          ! CHECK IF THE SEGEMENT NODES ARE AT INTERFACE
          IF (NPTIR.GT.0) THEN
            DO J = 1, NPTIR
              IF (NB1.EQ.NACHB(1,J)) IS_INTERFACE1 = .TRUE.
              IF (NB2.EQ.NACHB(1,J)) IS_INTERFACE2 = .TRUE.
            ENDDO
          ENDIF
          IS_INTERFACE = IS_INTERFACE1 .AND. IS_INTERFACE2
          ! CHECK IF THEY ARE NOT TRUE BOUNDARIES
          IF (IS_INTERFACE) THEN
            DO J = 1, NPTFR
              IF (NB1.EQ.NBOR(J)) IS_BOUNDARY1 = .TRUE.
              IF (NB2.EQ.NBOR(J)) IS_BOUNDARY2 = .TRUE.
            ENDDO
            ! IF ONE IS NOT A TRUE BOUNDARY
            IF (.NOT.(IS_BOUNDARY1 .AND. IS_BOUNDARY2)) THEN
              ! IT IS AN INTERFACE EDGE
              FRIN(ISEG) = 1
            ENDIF
          ENDIF
        ENDIF
      ENDDO
!
!---------------------------------------------------------------------
!
      RETURN
      END
