!                   **************************
                    SUBROUTINE USER_DROGUE_VEL
!                   **************************
     &           (UP,VP,WP,I1,I2,I3,IET,DATA1)
!
!
!***********************************************************************
! TELEMAC3D   V7P3
!***********************************************************************
!
!brief    SPECIFY VLEOCITIES OF THE DROHIES
!
!warning  MAY BE MODIFIED BY THE USER
!

!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!      USE INTERFACE_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
      
      INTEGER, INTENT(IN) :: I1,I2,I3,IET
      DOUBLE PRECISION, DIMENSION(6), INTENT(INOUT) :: UP,VP,WP
      DOUBLE PRECISION, DIMENSION(5), INTENT(IN) :: DATA1      

!-----------------------------------------------------------------------
      
      !| I1,I2,I3  |-->| NODE NUMBERS OF THE LOWEST LAYER OF THE PRISM 
      !                  IN WHICH THE PARTICLE IS LOCATED;  
      !                  THE NODE NUMBERS OF THE TOP LAYER IS GIVEN BY
      !                  I1+NPOIN2,I2+NPOIN2,I3+NPOIN2,
      !| IET       |-->| VERTICAL NUMBER OF THE PRISM IN WHICH THE 
      !                        PARTICLE IS LOCATED
      !| U,V,W     |-->| U,V AND W VELOCITIES AT THE SIX NODES OF THE 
      !                  PRISM IN WHICH THE PARTICLE IS LOCATED
      !| DATA1     |-->| ARRAY WITH VERTICAL PARAMETERS OF THE PARTICLE
!-----------------------------------------------------------------------      

!-----------------------------------------------------------------------

      !SELECT THE VELOCITY FIELD AT THE ELEMENT OF THE PARTICLE
      UP(1) =U%R(I1)
      UP(2) =U%R(I2)
      UP(3) =U%R(I3)
      UP(4) =U%R(I1+NPOIN2)
      UP(5) =U%R(I2+NPOIN2)
      UP(6) =U%R(I3+NPOIN2)
      VP(1) =V%R(I1)
      VP(2) =V%R(I2)
      VP(3) =V%R(I3)
      VP(4) =V%R(I1+NPOIN2)
      VP(5) =V%R(I2+NPOIN2)
      VP(6) =V%R(I3+NPOIN2)
      
      !ADD EXTRA NORTHWARD VELOCTY
      VP =VP+0.1D0
      
      
      !NO VERTICAL VELOCITY
      WP = 0.D0
      
      

!-----------------------------------------------------------------------
!
      RETURN
      END
