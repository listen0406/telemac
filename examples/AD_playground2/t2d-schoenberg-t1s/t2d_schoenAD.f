#ifdef COMPAD
!!#include "compad_component_handler.fpp"

      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
  
        USE DECLARATIONS_TELEMAC2D

        IMPLICIT NONE

        IF(DEBUG.GT.0)
     $      WRITE(LU,*) 'AD_TELEMAC2D_INITIALISATION_END [lib]'

! roughness parameter
!            DO I=1,NPOIN
!
! main channel ks=0.003
!               IF(CHESTR%R(I).GT.0.0025)THEN
!                 print*,'seed friction in main channel',i
!                 CALL DCO_T1S_SET( CHESTR%R(I), 1.D0, 1 )
!               ENDIF
! floodplains + groynes ks=0.002
!              IF(CHESTR%R(I).LT.0.0025)THEN
!                 print*,'seed friction in main channel',i
!                 CALL DCO_T1S_SET( CHESTR%R(I), 1.D0, 1 )
!               ENDIF 
!            ENDDO
!        CALL DCO_T1S_SET(DEBIT(2),  1.D0, 1);  PRINT *,' SEED  DEBIT(2)'
! water depth at boundary
!        CALL DCO_T1S_SET(HBOR%R(1), 1.D0, 1);  PRINT *,' SEED  HBOR(2)'

        ! roughness coefficient
        CALL DCO_T1S_SET( CHESTR%R, 1.D-3, 1 )
        !
        PRIVE%ADR(1)%P%R= 0.D0
        PRIVE%ADR(2)%P%R= 0.D0
        PRIVE%ADR(3)%P%R= 0.D0
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END

      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
          USE DECLARATIONS_TELEMAC2D
          USE DECLARATIONS_SISYPHE, ONLY : E

          IMPLICIT NONE

          INTEGER I

          PRINT *,'You called  AD_TELEMAC2D_TIMESTEP_END .'

          CALL DCO_T1S_GET( H%R, PRIVE%ADR(1)%P%R, 1 )
          CALL DCO_T1S_GET( U%R, PRIVE%ADR(2)%P%R, 1 )
          CALL DCO_T1S_GET( V%R, PRIVE%ADR(3)%P%R, 1 )

          PRINT *,'# SENSNORM 1 :: ', SQRT(SUM(PRIVE%ADR(1)%P%R**2))
          PRINT *,'# SENSNORM 2 :: ', SQRT(SUM(PRIVE%ADR(2)%P%R**2))
          PRINT *,'# SENSNORM 3 :: ', SQRT(SUM(PRIVE%ADR(3)%P%R**2))

! 
! If you have exploding tangents due to wetting/drying, you could try 
! some carefull cutting of the tangents
! The tangents of the water depth will be cutted, if their value is higher than CUTVALUE
! The value must be carefully chosen!
! If it is too high, you will get damped sensitivities
!	 CUTVALUE = 1.D0 
!	 DO  I=1,NPOIN	
! in PRIVE%ADR(1) the tangents of the water depth are saved
!	   AAA=abs(PRIVE%ADR(1)%P%R(I))
! here the criteria for the cutting is only the value of the tangents
!          IF ((AAA.GT.CUTVALUE)) THEN
! you could also use a combined criteria with small values of the water depth and high tangents
!            IF ((H%R(I).LT.0.0005D0).AND.(AAA.GT.CUTVALUE)) THEN

! here the exploding tangents are set to zero
!             CALL DCO_T1S_SET( H%R(I), 0, 1 )
! here the exploding tangents are set to TEMP
! our experience is, that it is better to set to zero
!             TEMP=SIGN(CUTVALUE,PRIVE%ADR(1)%P%R(I))
!             CALL DCO_T1S_SET( H%R(I), TEMP, 1 ) 
! As the prive%ADR(1) contains the tangents of H, you should also set this field to zero
! in order to see the right values in your output
! 	      PRIVE%ADR(1)%P%R(I)=0
! You could also set the tangents of the velocities to zero
!             CALL DCO_T1S_SET( U%R(I), 0.D0, 1 )
!             CALL DCO_T1S_SET( V%R(I), 0.D0, 1 )
!           ENDIF
!	 ENDDO

         
      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
#endif !  COMPAD
