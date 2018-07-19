!                    *****************
                     SUBROUTINE WCHIND
!                    *****************
!
     &(WC,C,S3D_CINI,S3D_CGEL,NPOIN3,S3D_HIND_TYPE)
!
!***********************************************************************
! TELEMAC3D   V7P0                                   21/08/2010
!***********************************************************************
!
!brief    MODELS HINDERED CONCENTRATION DEPENDENT SETTLING VELOCITY IN 3D
!+        ACCORDING TO EITHER 1. WHITEHOUSE ET AL. (2000):
!+
!+        WC = WC* (1 - C/S3D_CGEL)^5
!+
!+        OR 2. WINTERWERP (1999):
!+
!+        WC =
!+
!history  C. VILLARET & T. BENSON & D. KELLY (HR-WALLINGFORD)
!+        27/02/2014
!+        V7P0
!+   New developments in sediment merged on 25/02/2014.
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| C              |-->| CONCENTRATION OF SED AT NODES
!|                |   | (ACTUALLY TRAV1 BIEF OBJECT WORK ARRAY)
!| HN             |-->| WATER DEPTH
!| NPOIN3         |-->| TOTAL NUMBER OF POINTS IN 3D MESH
!| S3D_CGEL       |<--| SEDIMENT CONCENTRATION AT WHICH SEDIMENT FORMS
!|                |   | A WEAK SOIL (KG/M3)
!| S3D_CINI       |-->| THRESHOLD CONCENTRATION FOR HINDERING TO START
!| S3D_HIND_TYPE  |-->| 1:WHITEHOUSE ET AL. (2000), 2:WINTERWERP (1999)
!|                |-->| (NOTE THAT OPTION 2 IS NOT WORKING YET)
!| WC             |<->| SEDIMENT SETTLING VELOCITY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: WC,C
      DOUBLE PRECISION, INTENT(IN)  :: S3D_CINI, S3D_CGEL
      INTEGER, INTENT(IN)           :: S3D_HIND_TYPE, NPOIN3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          :: I
      DOUBLE PRECISION :: QRWC,CORR,PHI,PHI_P,PHI_STAR
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN3
!
!       ONLY APPLY HINDERING IF ABOVE THRESHOLD
!
        IF(C%R(I).GT.S3D_CINI) THEN
          IF(S3D_HIND_TYPE.EQ.1) THEN
!           WHITEHOUSE ET AL. (2000) HINDERED SETTLING (S3D_HIND_TYPE=1)
!           MODIFIED BY TBE TO ACCOUNT FOR TURBULENT SETTLING VELOCITY
!           MODEL (BECAUSE WCINI VARIES)
            PHI = (C%R(I)-S3D_CINI) / S3D_CGEL
            QRWC = 1.D0-PHI
!           N.B. WC IS POSITIVE
            WC%R(I) = MAX(WC%R(I)*QRWC**5,0.D0)
          ELSEIF(S3D_HIND_TYPE.EQ.2) THEN
            WRITE(LU,*) 'WINTERWERP HINDRED SETTLING DOES NOT WORK YET'
            CALL PLANTE(1)
            STOP
!           WINTERWERP (1999) HINDERED SETTLING (S3D_HIND_TYPE=2)
            PHI      = C%R(I)/S3D_CGEL
            PHI_P    = C%R(I)/2650.D0
            PHI_STAR = MIN(1.D0,PHI)
!           CV 0< CORRECTION <1
            CORR=(1.D0-PHI_STAR)*(1.D0-PHI_P)/(1.D0+2.5D0*PHI)
            CORR= MIN(MAX(CORR, 0.D0),1.D0)
            WC%R(I)  = WC%R(I)*CORR
          ELSE
            WRITE(LU,*) 'HINDERED SETTLING FORMULA MUST BE 1 OR 2'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END

