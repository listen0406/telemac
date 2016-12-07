#ifdef COMPAD    ! do that only for active compilation

      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        
        !  user should set this variable to the number of 
        !   derivatives wanted in RESULT file (DCO_XXX_GET below)
        INTEGER, PARAMETER  :: NumOfADVARs = 2
        INTEGER             :: i
        
        PRINT *,'You called T2D_PIER_T1S AD_TELEMAC2D_INITIALIZE_END.'
        
        PRINT *,'NADVAR                : ', NADVAR
        PRINT *,'AD_NUMOFDIR           : ', AD_NUMOFDIR
        PRINT *,'AD_SYMBLINSOLV        : ', AD_SYMBLINSOLV
        PRINT *,'AD_LINSOLV_RESETDERIV : ', AD_LINSOLV_RESETDERIV
        CALL DCO_T1S_SET( ZF%R, 1.D0, 1 )

        !! check if enough ADVARs are allocated
        !!  User should know how many he wants in the code here
        !!  tis number must match the obe given in the CAS file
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
        END IF
        
c$$$        DO I = 1, NADVAR
c$$$           ADVAR%ADR(i)%P%R = 0.D0
c$$$        END DO

      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END


      SUBROUTINE AD_TELEMAC2D_TIMESTEP_END
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        DOUBLE PRECISION :: tmp
        INTEGER, SAVE :: CNT = 0

        CNT = CNT + 1
!        PRINT *,'You called T2D_PIER_T1S  ',
!     $          'AD_TELEMAC2D_TIMESTEP_END .'
        CALL DCO_T1S_GET( U%R, ADVAR%ADR(1)%P%R, 1 )
        CALL DCO_T1S_GET( V%R, ADVAR%ADR(2)%P%R, 1 )
!        CALL DCO_T1S_GET( U%R, PRIVE%ADR(1)%P%R, 1 )
!        CALL DCO_T1S_GET( V%R, PRIVE%ADR(2)%P%R, 1 )
        PRINT *,'# ||U^(1)|| ',CNT,' :: ',SQRT(SUM(ADVAR%ADR(1)%P%R**2))
        PRINT *,'# ||V^(1)|| ',CNT,' :: ',SQRT(SUM(ADVAR%ADR(2)%P%R**2))

      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_END

      SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE
        USE DECLARATIONS_TELEMAC2D
        IMPLICIT NONE
        INTEGER :: COMPAD_I, COMPAD_I2
      
        PRINT *,'You called T2D_PIER_T1S ',
     $       ' AD_TELEMAC_MAIN_FINALIZE .'

        PRINT*,'# COMPAD VALUE / JACOBIAN TLM  d ZF%R/d CHESTR%R(i)'
c$$$          DO COMPAD_I=1, NPOIN
c$$$             COMPAD_I2 = COMPAD_I
c$$$            IF ( NCSIZE > 0 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
c$$$             WRITE(*,'(I6,4x,5(2X,E18.10e3))' )  
c$$$     $           COMPAD_I2, X(COMPAD_I2),Y(COMPAD_I2),
c$$$     $           ZF%R(COMPAD_I2),  ADVAR%ADR(1)%P%R(COMPAD_I2),
c$$$     $           ADVAR%ADR(2)%P%R(COMPAD_I2)
c$$$          ENDDO
        PRINT *,'# ||U^(1)|| :: ',SQRT(SUM(ADVAR%ADR(1)%P%R**2))
        PRINT *,'# ||V^(1)|| :: ',SQRT(SUM(ADVAR%ADR(2)%P%R**2))
        PRINT*, '# COMPAD VALUE / JACOBIAN END TLM'

        PRINT *,'NADVAR                : ', NADVAR
        PRINT *,'AD_NUMOFDIR           : ', AD_NUMOFDIR
        PRINT *,'AD_SYMBLINSOLV        : ', AD_SYMBLINSOLV
        PRINT *,'AD_LINSOLV_RESETDERIV : ', AD_LINSOLV_RESETDERIV

      END SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE

!
!
!
!                    ***************************
                     SUBROUTINE AD_GET_TELEMAC2D
!                    ***************************
!
     &(IVAR,ADOBJ)
!
!***********************************************************************
! TELEMAC2D   V7P2
!***********************************************************************
!
!brief    ASSOCIATE THE ARRAY ADOBJ%R TO THE APPROPRIATE
!         DIFFERENTED VARIBALE.
!
!history  S.E.BOURBAN (HRW)
!+        20/06/2016
!+        V7P2
!+   First version for gradients
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IVAR       |-->| ONE SPECIFIC DIFERENTIABLE VARIABLE
!| ADOBJ      |<->| MOST LIKELY ONE OF THE VARSOR%ADR(I_ADVAR)%P
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: IVAR
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: ADOBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      WRITE(LU,*) ' AD_SET_TELEMAC ', IVAR
      SELECT CASE (IVAR)
#if defined COMPAD_DCO_T1S
      CASE(1)
        CALL DCO_T1S_GET( U%R, ADOBJ%R, 1 )
      CASE(2)
        CALL DCO_T1S_GET( V%R, ADOBJ%R, 1 )
#endif
      CASE DEFAULT
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) 'ERREUR : IDENTIFIANT DIFFERENTIE INCONNU ',IVAR
          WRITE(LU,*) '  LA ROUTINE AD_GET_TELEMAC2D OU LE NOMBRE DE'
          WRITE(LU,*) '  VARIABLES DIFFERENCIEES SONT A METTRE A JOUR'
          WRITE(LU,*) '  -- OU BIEN LA CONFIGURATION NE S''APPLIQUE PAS'
          WRITE(LU,*) '  A LA DIFFERENTIATION ALGORITHMIQUE.'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) 'ERROR: UNKNOWN DIFFERENTIATED VARIABLE ',IVAR
          WRITE(LU,*) '  UPDATE EITHER SUBROUTINE AD_GET_TELEMAC2D'
          WRITE(LU,*) '  OR THE NUMBER OF DIFERENTIATED  VARIABLES'
          WRITE(LU,*) '  -- OR ALGORITHMIC DIFFERENTIATION MIGHT NOT BE'
          WRITE(LU,*) '  CONFIGURED.'
        ENDIF
        CALL PLANTE(1)
        STOP
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE AD_GET_TELEMAC2D
!
!                   ******************************
                    SUBROUTINE AD_SET_TELEMAC2D
!                   ******************************
!
     &(IVAR,ADOBJ)
!
!***********************************************************************
! TELEMAC2D   V7P2
!***********************************************************************
!
!brief    ASSOCIATE THE ARRAY ADOBJ%R TO THE APPROPRIATE
!         DIFFERENTED VARIBALE.
!
!history  S.E.BOURBAN (HRW)
!+        20/06/2016
!+        V7P2
!+   First version for gradients
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IVAR       |-->| ONE SPECIFIC DIFERENTIABLE VARIABLE
!| ADOBJ      |<->| MOST LIKELY ONE OF THE VARSOR%ADR(I_ADVAR)%P
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: IVAR
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: ADOBJ
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IPOIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      WRITE(LU,*) ' AD_SET_TELEMAC ', IVAR
      SELECT CASE (IVAR)
#if defined COMPAD_DCO_T1S || COMPAD_DCO1_T1V
      CASE(1)
        CALL DCO_T1S_SET( U%R, ADOBJ%R, 1 )
      CASE(2)
        CALL DCO_T1S_SET( V%R, ADOBJ%R, 1 )
#endif
      CASE DEFAULT
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) 'ERREUR : IDENTIFIANT DIFFERENTIE INCONNU ',IVAR
          WRITE(LU,*) '  LA ROUTINE AD_SET_TELEMAC2D OU LE NOMBRE DE'
          WRITE(LU,*) '  VARIABLES DIFFERENCIEES SONT A METTRE A JOUR'
          WRITE(LU,*) '  -- OU BIEN LA CONFIGURATION NE S''APPLIQUE PAS'
          WRITE(LU,*) '  A LA DIFFERENTIATION ALGORITHMIQUE.'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) 'ERROR: UNKNOWN DIFFERENTIATED VARIABLE ',IVAR
          WRITE(LU,*) '  UPDATE EITHER SUBROUTINE AD_SET_TELEMAC2D'
          WRITE(LU,*) '  OR THE NUMBER OF DIFERENTIATED  VARIABLES'
          WRITE(LU,*) '  -- OR ALGORITHMIC DIFFERENTIATION MIGHT NOT BE'
          WRITE(LU,*) '  CONFIGURED.'
        ENDIF
        CALL PLANTE(1)
        STOP
      END SELECT
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE AD_SET_TELEMAC2D


#endif !  COMPAD

