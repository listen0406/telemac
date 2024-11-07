!                   ***********************
                    SUBROUTINE CALC_COMPLEO
!                   ***********************
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    COMPUTES VARIABLE COMPLEO OUTSIDE PRERES_TELEMAC2D
!+        AS PREVIOUSLY DONE
!+        NEEDED NOT TO UPDATE COMPLEO IF ONLY WRITE RESTART FILE
!+        WITHOUT WRITING RESULTS FILE
!
!history  C.-T. PHAM (LNHE)
!+        17/06/2024
!+        V9P0
!+   Creation from PRERES_TELEMAC2D
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TELEMAC2D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER LTT
!
!-----------------------------------------------------------------------
!
      CALL UPDATE_LEO
      IF(LEO) COMPLEO=COMPLEO+1
!
      RETURN
      END
