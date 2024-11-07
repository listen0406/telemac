!                   *********************
                    SUBROUTINE UPDATE_LEO
!                   *********************
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Update the graphic printouts flag (LEO)
!         This should only be used for finite elements.
!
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
!     This should only be called for finite elements
      IF(EQUA(1:15).NE.'SAINT-VENANT VF') THEN
        IF (LT.EQ.0.AND.
     &      (DT*PTINIG.GE.DUREE.OR.DT*LEOPRD.GE.DUREE)) THEN
!           Always write the first timestep in this case
            LEO=.TRUE.
        ELSE
!           Else writes results only when the number of the current
!           time step is at least equal to the required number of 
!           first time step for graphic printouts
            LTT=(LT/LEOPRD)*LEOPRD
            LEO=LT.EQ.LTT.AND.LT.GE.PTINIG
        ENDIF
      ENDIF
!
      RETURN
      END
