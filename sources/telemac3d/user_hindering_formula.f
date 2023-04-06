!                  *********************************
                   SUBROUTINE USER_HINDERING_FORMULA
!                  *********************************
!
     &(WCHU,C,CINI,CGEL,NPOIN3)
!
!***********************************************************************
! TELEMAC3D   V8P4                                   14/03/2023
!***********************************************************************
!
!brief    USER SUBROUTINE TO CUSTOMIZE THE HINDERING FORMULATIONS
!+        ACCORDING TO EITHER 1. WHITEHOUSE ET AL. (2000):
!+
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
