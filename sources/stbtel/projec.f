!                       *****************
                        SUBROUTINE PROJEC
!                       *****************
!
     &(X , Y , ZF , XRELV , YRELV , ZRELV , NBAT ,
     & NBOR , NPTFR , NFOND , NBFOND , FOND , DM ,
     & FONTRI , CORTRI , MAILLE,NGEO,KP1BOR)
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Interpolation of bathymetric values onto the mesh
!
!history  J.C. GALLAND (LNH)
!+        24/04/91
!+        V5P2
!+   Creation of the subroutine.
!
!history  P. LANG (SOGREAH)
!+        09/11/94
!+        V5P2
!+   Modifications TRIGRID.
!
!history  P. CHAILLET (LNH)
!+        01/07/96
!+        V5P2
!+   Modifications FASTTABS
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y         |-->| MESH COORDINATES
!| ZF          |<--| BOTTOM VALUES
!| XRELV,YRELV |-->| BATHYMETRIC COORDINATES
!| ZRELV       |-->| BATHYMETRIC VALUES
!| NBAT        |-->| NUMBER OF BATHYMETRIC VALUES
!| NBOR        |-->| NUMBERING OF THE BOUNDARY NODES
!| NPTFR       |-->| NUMBER OF BOUNDARY NODES
!| NFOND       |-->| LOGICAL UNITS OF BATHYMETRIC FILES
!| NBFOND      |-->| NUMBER OF BATHYMETRIC FILES (5 MAXI)
!| FOND        |-->| NAMES OF THE BATHYMETRIC FILES
!| DM          |-->| MINIMUM DISTANCE TO THE DOAMIN BORDER FOR
!|             |   | THE BATHYMETRIC INTERPOLATION
!| FONTRI      |-->| WHETHER BATHYMETRIC VALUES ARE IN TRIGRID
!| CORTRI      |-->| CORRECTION OF BATHYMETRIC VALUE FOR TRIGRID
!| MESH        |-->| MESH
!| NDP         |-->| NUMBER OF NODE PER ELEMENT
!| NPOIN       |-->| TOTAL NUMBER OF NODES IN THE MESH
!| NELEM       |-->| TOTAL NUMBER OF ELEMENTS IN THE MESH
!| NPMAX       |-->| ACTUAL SIWE OF THE X AND Y ARRAYS
!|             |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NELMAX      |-->| ACTUAL SIZE OF THE ARRAYS TO DO WITH ELEMENTS
!|             |   | (NELMAX = NELEM + 0.2*NELEM)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NPOIN
      USE INTERFACE_STBTEL, EX_PROJEC => PROJEC
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NPTFR, NBAT, NBFOND
      INTEGER, INTENT(IN) :: NFOND(*) , NBOR(NPTFR,2)
      INTEGER, INTENT(IN) :: NGEO, KP1BOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: XRELV(*) , YRELV(*) , ZRELV(*)
      DOUBLE PRECISION, INTENT(IN) :: X(*) , Y(*) , DM
      DOUBLE PRECISION, INTENT(IN) :: CORTRI
      DOUBLE PRECISION, INTENT(INOUT) :: ZF(*)
      CHARACTER(LEN=72), INTENT(IN) :: FOND(NBFOND)
      CHARACTER(LEN=9), INTENT(IN) ::  MAILLE
      LOGICAL, INTENT(IN) :: FONTRI
!
      INTEGER I , NPT , IVOIS
      INTEGER NP(5)
      DOUBLE PRECISION DIST , DIST2
!
!=======================================================================
!     PARSING BATHYMETRIC FILES
!=======================================================================
!
      CALL LECFON (XRELV,YRELV,ZRELV,NBAT,NFOND,NBFOND,NP,NPT,
     &             FONTRI,CORTRI,MAILLE,NGEO)
!
      IF (.NOT.FONTRI) THEN
        IF (NBFOND.NE.0) WRITE(LU,4000)
!
        DO I = 1,NBFOND
          WRITE(LU,4100) I,FOND(I),I,NP(I)
        ENDDO
      ENDIF
!
!=======================================================================
!     INTERPOLATING BATHYMETRY AT NODE I FROM SROUNDING BATHYMETRIC
!     VALUES from WITHIN THE DOMAINE
!=======================================================================
!
      CALL FASP (X,Y,ZF,NPOIN,XRELV,YRELV,ZRELV,NPT,NBOR,KP1BOR,
     &           NPTFR,DM)
!
!=======================================================================
!     SOME NODES MIGHT NOT HAVE BEEN PROCESSED THROUGH FASP (BECAUSE OF
!     LACK OF BATHYMETRIC DATA). THESE WOULD HAVE BEEN SET TO -1.E6.
!     THE NEAREST VALUE IS THEREFORE SET AT THOSE NODES.
!=======================================================================
!
      DO I=1,NPOIN
        IF(ZF(I).LT.-0.9D6) THEN
          DIST = 1.D12
          DO IVOIS = 1 , NPOIN
            DIST2 = ( X(I)-X(IVOIS) )**2 + ( Y(I)-Y(IVOIS) )**2
            IF(DIST2.LT.DIST.AND.ZF(IVOIS).GT.-0.9D6) THEN
              DIST = DIST2
              ZF(I) = ZF(IVOIS)
            ENDIF
          ENDDO
          WRITE(LU,4200) I,X(I),Y(I),ZF(I)
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
 4000 FORMAT(//,1X,'INTERPOLATION OF BOTTOM TOPOGRAPHY FROM :',/,
     &          1X,'-----------------------------------------',/)
 4100 FORMAT(1X,'BOTTOM ',I1,' : ',A72,/,
     &       1X,'NUMBER OF POINTS READ IN THE BOTTOM TOPOGRAPHY FILE ',
     &       I1,' : ',I6,/)
 4200 FORMAT('POINT : ',I5,' X = ',F10.1,' Y = ',F10.1,
     &       '  NO DATA , ZF : ',F8.2)
!
      RETURN
      END
