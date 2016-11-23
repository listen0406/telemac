#ifdef COMPAD    ! do that only for active compilation

      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE

        PRINT *,'You called T2D_PIER_T1S AD_TELEMAC2D_INITIALIZE_END.'

        CALL DCO_T1S_SET( ZF%R, 1.D0, 1 )
        !!  reset tangent output space
        PRIVE%ADR(1)%P%R = 0.D0
        PRIVE%ADR(2)%P%R = 0.D0
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END


      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        DOUBLE PRECISION :: tmp
        INTEGER, SAVE :: CNT = 0

        CNT = CNT + 1
!        PRINT *,'You called T2D_PIER_T1S  ',
!     $          'AD_TELEMAC2D_TIMESTEP_END .'

        CALL DCO_T1S_GET( U%R, PRIVE%ADR(1)%P%R, 1 )
        CALL DCO_T1S_GET( V%R, PRIVE%ADR(2)%P%R, 1 )
        PRINT *,'# ||U^(1)|| ',CNT,' :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
        PRINT *,'# ||V^(1)|| ',CNT,' :: ',SQRT(SUM(PRIVE%ADR(2)%P%R**2))

      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END

      SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE

          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE
          INTEGER :: COMPAD_I, COMPAD_I2

          PRINT *,'You called T2D_PIER_T1S ',
     $          ' AD_TELEMAC_MAIN_FINALIZE .'

          PRINT*,'# COMPAD VALUE / JACOBIAN TLM  d ZF%R/d CHESTR%R(i)'
          DO COMPAD_I=1, NPOIN
             COMPAD_I2 = COMPAD_I
            IF ( NCSIZE > 0 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
             WRITE(*,'(I6,4x,5(2X,E18.10e3))' )  
     $           COMPAD_I2, X(COMPAD_I2),Y(COMPAD_I2),
     $           ZF%R(COMPAD_I2),  PRIVE%ADR(1)%P%R(COMPAD_I2),
     $           PRIVE%ADR(2)%P%R(COMPAD_I2)
          ENDDO
          PRINT *,'# ||U^(1)|| :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
          PRINT *,'# ||V^(1)|| :: ',SQRT(SUM(PRIVE%ADR(2)%P%R**2))
          PRINT*, '# COMPAD VALUE / JACOBIAN END TLM'
      END SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE

#endif !  COMPAD

