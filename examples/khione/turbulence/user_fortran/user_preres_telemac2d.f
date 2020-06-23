!                    ********************************
                     SUBROUTINE USER_PRERES_TELEMAC2D
!                    ********************************
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    PREPARES THE USER VARIABLES WHICH WILL BE WRITTEN TO
!+                THE RESULTS FILE OR TO THE LISTING.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
      USE DECLARATIONS_KHIONE, ONLY : KGM,EPSGM,ALPGM,NUTGM
      USE INTERFACE_TELEMAC2D, EX_USER_PRERES_TELEMAC2D
     &                         => USER_PRERES_TELEMAC2D

!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMAX,P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL OV('X=Y     ', X=PRIVE1, Y=KGM%R, DIM1=NPOIN)
      CALL OV('X=Y     ', X=PRIVE2, Y=EPSGM%R, DIM1=NPOIN)
      CALL OV('X=Y     ', X=PRIVE4, Y=NUTGM%R, DIM1=NPOIN)
      CALL OV('X=Y     ', X=PRIVE3, Y=ALPGM%R, DIM1=NPOIN)
!
!=======================================================================
!
      RETURN
      END
