      include '../t2d_flushing_v01.f'


#ifdef COMPAD    ! do that only for active compilation

      SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE

          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE 
          INTEGER :: COMPAD_I, COMPAD_I2
 
          PRINT *,'You called T2D_FLUSHING_V01 ',
     $          ' AD_TELEMAC_MAIN_FINALIZE .'

          PRINT*,'# COMPAD VALUE / JACOBIAN TLM  d ZF%R/d CHESTR%R(i)'
          DO COMPAD_I=1, NPOIN
             COMPAD_I2 = COMPAD_I
             IF ( NCSIZE > 0 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
             WRITE(*,'(I6,4x,4(2X,E18.10e3))' )  
     $            COMPAD_I2, X(COMPAD_I),Y(COMPAD_I),
     $            ZF%R(COMPAD_I),  PRIVE%ADR(1)%P%R(COMPAD_I)
          ENDDO
          PRINT *,'# SENSNORM  :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
          PRINT*, '# COMPAD VALUE / JACOBIAN END TLM'
      END SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE



      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE 
      
!      PRINT *,'You called T2D_FLUSHING_V01 AD_TELEMAC2D_INITIALIZE_END.'
        ! number of siphen (first dime of *sip) NSIPH
!!$        CALL DCO_T1S_SET( ALTSIP%R(1,1), 1.D0, 1 )
!!$        CALL DCO_T1S_SET( ALTSIP%R(1,2), 1.D0, 1 )
!!$        CALL DCO_T1S_SET( SECSIP%R(1), 1.D0, 1 )
!        ALTSIP%R = 3.D0 * ALTSIP%R
!        SECSIP%R = 3.D0 * SECSIP%R

        CALL DCO_T1S_SET( ALTSIP%R, 1.D0, 1 )
        CALL DCO_T1S_SET( SECSIP%R, 1.D0, 1 )
        
        !!  reset tangent output space
        PRIVE%ADR(1)%P%R = 0.D0
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END



      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        DOUBLE PRECISION :: tmp

        PRINT *,'You called T2D_FLUSHING_V01  ',
     $          'AD_TELEMAC2D_TIMESTEP_END .'

        CALL DCO_T1S_GET( T%ADR(1)%P%R(2015), tmp, 1 )
        PRINT *,' T(2015) T!S  :: ', tmp

!       TRACER :: should change -- but does not change
!        CALL DCO_T1S_GET( T%ADR(1)%P%R, PRIVE%ADR(1)%P%R, 1 )
!       WATER EXCHANGE :: should change -- but does not change
        
        CALL DCO_T1S_GET( SMH%R, PRIVE%ADR(1)%P%R, 1 )
!       
!        CALL DCO_T1S_GET( DSIP%R, PRIVE%ADR(1)%P%R, 1 )
!        PRINT *,'||T||     :: ',SQRT(SUM(T%ADR(1)%P%R**2))
!        PRINT *,'DISP      :: ',DSIP%R
        PRINT *,'SENSNORM  :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))

      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END

#endif !  COMPAD 

