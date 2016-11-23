#ifdef COMPAD    ! do that only for active compilation
      SUBROUTINE AD_TELEMAC2D_MAIN_INIT
          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE 
          PRINT *,'You called T2D_PIER_A1S AD_TELEMAC2D_MAIN_INIT.'
!          CALL DCO_A1S_TAPE_CREATE(  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
      END SUBROUTINE AD_TELEMAC2D_MAIN_INIT


      SUBROUTINE AD_TELEMAC2D_TIMESTEP_BEGIN
          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE
          INTEGER, SAVE :: CNT = 0
c$$$          IF ( 0 .EQ. CNT ) THEN 
c$$$             PRINT *,'You called T2D_PIER_A1S ',
c$$$     $            'AD_TELEMAC2D_TIMESTEP BEGIN.'
c$$$             PRINT *,'  Start tape creation ... '
c$$$      !     CALL DCO_A1S_TAPE_SWITCH_TO_ACTIVE
c$$$             CALL DCO_A1S_TAPE_CREATE(  )
c$$$      !          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( CHESTR%R  )
c$$$             CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%X%R  )
c$$$             CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%Y%R  )
c$$$             CALL DCO_A1S_TAPE_REGISTER_VARIABLE( ZF%R  )
c$$$             CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%XEL%R  )
c$$$             CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%YEL%R  )
c$$$             CALL DCO_A1S_TAPE_PRINT_STATISTICS
c$$$             PRINT *,' MESH%X%R   TI  ', MAXVAL( MESH%X%R%j )
c$$$             PRINT *,' MESH%Y%R   TI  ', MAXVAL( MESH%Y%R%j )
c$$$             PRINT *,' ZF%R       TI  ', MAXVAL( ZF%R%j )
c$$$             PRINT *,' MESH%XEL%R TI  ', MAXVAL( MESH%XEL%R%j )
c$$$             PRINT *,' MESH%YEL%R TI  ', MAXVAL( MESH%YEL%R%j )
c$$$          END IF
          CNT = CNT + 1
      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_BEGIN

      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE
c$$$          PRINT *,'You called T2D_PIER_A1S AD_TELEMAC2D_INITIALIZE_END.'
c$$$          PRINT *,'  Start tape creation ... '
c$$$!          CALL DCO_A1S_TAPE_SWITCH_TO_ACTIVE
c$$$          CALL DCO_A1S_TAPE_CREATE(  )
c$$$!!          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( CHESTR%R  )
c$$$          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%X%R  )
c$$$          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%Y%R  )
c$$$          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( ZF%R  )
c$$$          CALL DCO_A1S_TAPE_PRINT_STATISTICS
c$$$          PRINT *,' MESH%X%R   TI  ', MAXVAL( MESH%X%R%j )
c$$$          PRINT *,' MESH%Y%R   TI  ', MAXVAL( MESH%Y%R%j )
c$$$          PRINT *,' ZF%R       TI  ', MAXVAL( ZF%R%j )
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END


      SUBROUTINE AD_TELEMAC2D_END
          USE IEEE_ARITHMETIC
          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE
          DOUBLE PRECISION, DIMENSION(41364) :: xela, yela
          PRINT *,'You called T2D_PIER_A1S AD_TELEMAC2D_MAIN_FINALIZE .'
          CALL DCO_A1S_TAPE_REGISTER_OUTPUT_VARIABLE( V%R(1534)  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          CALL DCO_A1S_TAPE_ZERO_ADJOINTS
          CALL DCO_A1S_SET(V%R(1534), 1.D0, -1 )
!!!          CALL DCO_A1S_SET(ZF%R(121), 1.D0, -1 )
!!!          CALL DCO_A1S_SET(ZF%R, 1.D0, -1 )
          CALL DCO_A1S_TAPE_INTERPRET_ADJOINT
          PRINT *,'  SIZE MESH%x%R        ', SIZE(MESH%x%R)
          PRINT *,'  SIZE PRIVE(1)        ', SIZE(PRIVE%ADR(1)%P%R)
          PRINT *,'  SIZE MESH%Y%R        ', SIZE(MESH%y%R)
          PRINT *,'  SIZE PRIVE(2)        ', SIZE(PRIVE%ADR(2)%P%R)
          PRINT *,'  SIZE ZF%R            ', SIZE(ZF%R)
          PRINT *,'  SIZE PRIVE(3)        ', SIZE(PRIVE%ADR(3)%P%R)

          CALL DCO_A1S_GET( MESH%X%R , PRIVE%ADR(1)%P%R, -1 )
          CALL DCO_A1S_GET( MESH%Y%R , PRIVE%ADR(2)%P%R, -1 )
          CALL DCO_A1S_GET( ZF%R, PRIVE%ADR(3)%P%R, -1 )

 !!         CALL DCO_A1S_TAPE_PRINTER

c$$$          CALL PRINT_SENS( 'X', MESH%X%R, PRIVE%ADR(1)%P%R,
c$$$     $         'AD_TELEMAC2D_END' )
c$$$          CALL PRINT_SENS( 'Y', MESH%Y%R, PRIVE%ADR(2)%P%R,
c$$$     $         'AD_TELEMAC2D_END' )
c$$$          CALL PRINT_SENS( 'ZF', ZF%R, PRIVE%ADR(3)%P%R,
c$$$     $         'AD_TELEMAC2D_END' )
c$$$
          CALL PRINT_GNORM( 'X', MESH%X%R, PRIVE%ADR(1)%P%R,
     $         'AD_TELEMAC2D_END' )
          CALL PRINT_GNORM( 'Y', MESH%Y%R, PRIVE%ADR(2)%P%R,
     $         'AD_TELEMAC2D_END' )
          CALL PRINT_GNORM( 'ZF', ZF%R, PRIVE%ADR(3)%P%R,
     $         'AD_TELEMAC2D_END' )
          PRINT *,' MESH%X%R   TI  ', MAXVAL( MESH%X%R%j )
          PRINT *,' MESH%Y%R   TI  ', MAXVAL( MESH%Y%R%j )
          PRINT *,' ZF%R       TI  ', MAXVAL( ZF%R%j )

          PRINT *,' MESH%XEL%R TI  ', MINVAL( MESH%XEL%R%j ),' .. ', MAXVAL( MESH%XEL%R%j )
          CALL DCO_A1S_GET( MESH%XEL%R,xela, -1)
          CALL PRINT_GNORM( 'XEL', MESH%XEL%R, xela, 'AD_TELEMAC2D_END' )
          PRINT *,' MESH%YEL%R TI  ', MINVAL( MESH%YEL%R%j ),' .. ', MAXVAL( MESH%YEL%R%j )
          CALL DCO_A1S_GET( MESH%YEL%R,yela, -1)
          CALL PRINT_GNORM( 'YEL', MESH%YEL%R, yela, 'AD_TELEMAC2D_END' )

        CONTAINS
 
          SUBROUTINE PRINT_SENS( VNAME, VAL, SENS, RNAME )
              USE DECLARATIONS_SISYPHE
              CHARACTER(LEN=*), INTENT(IN)               :: VNAME 
              DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: VAL 
              DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: SENS 
              CHARACTER(LEN=*), INTENT(IN)               :: RNAME 
              INTEGER                        :: COMPAD_I, COMPAD_I2
              DOUBLE PRECISION         :: mmin, mmax
              
              PRINT*,'# COMPAD VALUE/JACOBIAN ',VNAME,'   :: i x y ', 
     $             VNAME, ' SENS  [', RNAME, ']'
              mmin = MINVAL(DCO_A1S_GET_VALUE(SENS))
              mmax = MAXVAL(DCO_A1S_GET_VALUE(SENS))
              print *,'# DRV INFNANTEST ',
     $         .NOT. ALL(IEEE_IS_FINITE(SENS)),
     $         DCO_A1S_GET_VALUE(mmin), DCO_A1S_GET_VALUE(mmax)
 
              DO COMPAD_I = LBOUND(VAL,1), UBOUND(VAL,1) !! 1, NPOIN
                 COMPAD_I2 = COMPAD_I
                 IF ( NCSIZE > 1 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
                 WRITE(*,'(I6,4x,2X,4(E22.10e3))' )  
     $                COMPAD_I2, X(COMPAD_I),Y(COMPAD_I),VAL(COMPAD_I),
     $                SENS(COMPAD_I)
              ENDDO
              CALL PRINT_GNORM( VNAME, VAL, SENS, RNAME )
              PRINT*,'# COMPAD VALUE/JACOBIAN END  ', VNAME, ' [', 
     $             RNAME, ']'
          END SUBROUTINE PRINT_SENS
          SUBROUTINE PRINT_GNORM( VNAME, VAL, SENS, RNAME )
              USE DECLARATIONS_SISYPHE
              CHARACTER(LEN=*), INTENT(IN)               :: VNAME 
              DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: VAL 
              DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: SENS 
              CHARACTER(LEN=*), INTENT(IN)               :: RNAME 

              PRINT *,'# GRAD NORM ',VNAME,' :: ', SQRT(SUM(SENS**2))
              END SUBROUTINE PRINT_GNORM

          END SUBROUTINE AD_TELEMAC2D_END

c$$$      SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE
c$$$
c$$$          USE DECLARATIONS_TELEMAC2D
c$$$          IMPLICIT NONE
c$$$          INTEGER :: COMPAD_I, COMPAD_I2
c$$$
c$$$          PRINT *,'You called T2D_PIER_A1S ',
c$$$     $          ' AD_TELEMAC_MAIN_FINALIZE .'
c$$$
c$$$          PRINT*,'# COMPAD VALUE / JACOBIAN TLM  d ZF%R/d CHESTR%R(i)'
c$$$          DO COMPAD_I=1, NPOIN
c$$$             COMPAD_I2 = COMPAD_I
c$$$            IF ( NCSIZE > 0 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
c$$$             WRITE(*,'(I6,4x,5(2X,E18.10e3))' )  
c$$$     $           COMPAD_I2, X(COMPAD_I2),Y(COMPAD_I2),
c$$$     $           ZF%R(COMPAD_I2),  PRIVE%ADR(1)%P%R(COMPAD_I2),
c$$$     $           PRIVE%ADR(2)%P%R(COMPAD_I2)
c$$$          ENDDO
c$$$          PRINT *,'# ||U^(1)|| :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
c$$$          PRINT *,'# ||V^(1)|| :: ',SQRT(SUM(PRIVE%ADR(2)%P%R**2))
c$$$          PRINT*, '# COMPAD VALUE / JACOBIAN END TLM'
c$$$      END SUBROUTINE AD_TELEMAC2D_MAIN_FINALIZE
c$$$



#endif !  COMPAD

