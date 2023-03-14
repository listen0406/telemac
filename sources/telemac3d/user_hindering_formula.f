!                   *****************
                    SUBROUTINE USER_HINDERING_FORMULA
!                   *****************
!
     &(WCHU,C,CINI,CGEL,NPOIN3)
!
!***********************************************************************
! TELEMAC3D   V8P4                                   14/03/2023
!***********************************************************************
!
!brief    MODELS HINDERED CONCENTRATION DEPENDENT SETTLING VELOCITY IN 3D
!+        ACCORDING TO EITHER 1. WHITEHOUSE ET AL. (2000):
!+
!+        WCHU = WCHU* (1 - C/CGEL)^5
!+
!+        OR 2. WINTERWERP (1999):
!+
!+        WCHU =
!+
!history  C. VILLARET & T. BENSON & D. KELLY (HR-WALLINGFORD)
!+        27/02/2014
!+        V7P0
!+   New developments in sediment merged on 25/02/2014.
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| C              |-->| CONCENTRATION OF SED AT NODES
!|                |   | (ACTUALLY TRAV1 BIEF OBJECT WORK ARRAY)
!| WCHU           |<->| SEDIMENT SETTLING VELOCITY
!| CGEL           |<--| SEDIMENT CONCENTRATION AT WHICH SEDIMENT FORMS
!|                |   | A WEAK SOIL (KG/M3)
!| CINI           |-->| THRESHOLD CONCENTRATION FOR HINDERING TO START
!!                |-->| (NOTE THAT OPTION 2 IS NOT WORKING YET)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: C
      INTEGER, INTENT(IN)           :: NPOIN3
      DOUBLE PRECISION, INTENT(INOUT) :: WCHU(NPOIN3)
      DOUBLE PRECISION, INTENT(IN)  :: CINI, CGEL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      INTEGER          :: I
!      DOUBLE PRECISION :: QRWC,CORR,PHI,PHI_P,PHI_STAR
!
!-----------------------------------------------------------------------
!
!      ADD EXAMPLE HINDERING FORMULA HERE !!!!
!     
!-----------------------------------------------------------------------
!
      RETURN
      END

