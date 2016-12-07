#ifdef COMPAD    ! do that only for active compilation
      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        
        !  user should set this variable to the number of 
        !   derivatives wanted in RESULT file (DCO_XXX_GET below)
        INTEGER, PARAMETER  :: NumOfADVARs = 2
        INTEGER             :: i
        
        !! check if enough ADVARs are allocated
        !!  User should know how many he wants in the code here
        !!  this number must match the one given in the CAS file
        IF ( NumOfADVARs .GT. NADVAR ) THEN
           IF(LNG.EQ.1) THEN
              WRITE(LU,*) 'ERROR: NUMBER OF ADVAR DOES NOT MATCH.'
              WRITE(LU,*) '  GIVEN IN CAS FILE  : ', NADVAR
              WRITE(LU,*) '  REQUIRED IN FORTRAN FILE : ',NumOfADVARs
           ELSEIF(LNG.EQ.2) THEN
              WRITE(LU,*) 'ERROR: NUMBER OF ADVAR DOES NOT MATCH.'
              WRITE(LU,*) '  GIVEN IN CAS FILE  : ', NADVAR
              WRITE(LU,*) '  REQUIRED IN FORTRAN FILE : ',NumOfADVARs
           ENDIF
           CALL PLANTE(1)
           STOP
        END IF
        !! as long as no proper T1S mechanism exist :  
        !!      initialise tangets to zero 
        DO I = 1, NADVAR
           ADVAR%ADR(i)%P%R = 0.D0
        END DO

        !! DO THE SEEDING OF TANGENTS
        CALL DCO_T1S_SET( ZF%R, 1.D0, 1 )

      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END


      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        INTEGER       :: I
        INTEGER, SAVE :: CNT = 0

        CNT = CNT + 1
        CALL DCO_T1S_GET( U%R, ADVAR%ADR(1)%P%R, 1 )
        CALL DCO_T1S_GET( V%R, ADVAR%ADR(2)%P%R, 1 )
        DO I = 1, NADVAR
           WRITE(LU,*) '# AD NORM ||',TRIM(NAMES_ADVAR(i)),'||  (',
     $        CNT,')  :: ',  SQRT(SUM(ADVAR%ADR(i)%P%R**2))
        END DO
      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END

      SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        INTEGER :: I, I2, I3
      
        WRITE(LU,*) '# COMPAD VALUE / DERIVATIVES T1S '
        WRITE(LU,'(A6,4x,3(A20))', ADVANCE='NO') 'I','X','Y','ZF'
        DO I3 = 1, NADVAR
           WRITE(LU,'(A20)', ADVANCE='NO') TRIM(NAMES_ADVAR(I3))
        END DO
        WRITE(LU,*)
        DO I=1, NPOIN
           I2 = I
           IF ( NCSIZE > 0 ) I2 = MESH%KNOLG%I(I)
             WRITE(*,'(I6,4x,3(2X,E18.10e3))', ADVANCE='NO' )  
     $          I2, X(I2),Y(I2),ZF%R(I2)
             DO I3 = 1, NADVAR
                WRITE(LU,'(2X,E18.10e3)', ADVANCE='NO')
     $               ADVAR%ADR(I3)%P%R(I2)
             END DO
             WRITE(LU,*)
          ENDDO
        DO I = 1, NADVAR
           PRINT *,'# AD NORM ||',TRIM(NAMES_ADVAR(i)),'||',
     $          SQRT(SUM(ADVAR%ADR(i)%P%R**2))
        END DO
        PRINT*, '# COMPAD VALUE / JACOBIAN END TLM'
        PRINT *,'# NADVAR                :: ', NADVAR
        PRINT *,'# AD_NUMOFDIR           :: ', AD_NUMOFDIR
        PRINT *,'# AD_SYMBLINSOLV        :: ', AD_SYMBLINSOLV
        PRINT *,'# AD_LINSOLV_RESETDERIV :: ', AD_LINSOLV_RESETDERIV
        PRINT *,'# AD_LINSOLV_DERIVATIVE_CONVERGENCE :: ', 
     $       AD_LINSOLV_DERIVATIVE_CONVERGENCE
      END SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE

#endif !  COMPAD

