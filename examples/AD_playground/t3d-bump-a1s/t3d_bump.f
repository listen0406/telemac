#ifdef COMPAD    ! do that only for active compilation

      SUBROUTINE AD_TELEMAC3D_MAIN_INIT
          USE DECLARATIONS_TELEMAC3D
          IMPLICIT NONE 
          PRINT *,'You called T3D_BUMP AD_TELEMAC3D_MAIN_INIT.'
          STOP
!          CALL DCO_A1S_TAPE_CREATE(  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
      END SUBROUTINE AD_TELEMAC3D_MAIN_INIT


      SUBROUTINE AD_TELEMAC3D_INITIALISATION_END
          USE DECLARATIONS_TELEMAC3D
          IMPLICIT NONE
          PRINT *,'You called T2D_BUMP AD_TELEMAC3D_INITIALIZE_END.'
          PRINT *,'  Start tape creation ... '
!          CALL DCO_A1S_TAPE_SWITCH_TO_ACTIVE
          CALL DCO_A1S_TAPE_CREATE(  )
!          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( CHESTR%R  )
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( RUGOF%R  )
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( ZF%R  )
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
      END SUBROUTINE AD_TELEMAC3D_INITIALISATION_END


      SUBROUTINE AD_TELEMAC3D_END
          USE IEEE_ARITHMETIC
          USE DECLARATIONS_TELEMAC3D
          IMPLICIT NONE
          DOUBLE PRECISION         :: mmin, mmax
          INTEGER                  :: COMPAD_I, COMPAD_I2
          PRINT *,'You called T2D_BUMP AD_TELEMAC3D_MAIN_FINALIZE .'
          CALL DCO_A1S_TAPE_REGISTER_OUTPUT_VARIABLE( Z  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          CALL DCO_A1S_TAPE_ZERO_ADJOINTS
          CALL DCO_A1S_SET(Z, 1.D0, -1 )
!!!          CALL DCO_A1S_SET(ZF%R(121), 1.D0, -1 )
!!!          CALL DCO_A1S_SET(ZF%R, 1.D0, -1 )
          CALL DCO_A1S_TAPE_INTERPRET_ADJOINT
          CALL DCO_A1S_GET( ZF%R, PRIVE%ADR(1)%P%R(1:1452), -1 )
!          CALL DCO_A1S_GET( CHESTR%R, PRIVE%ADR(1)%P%R, -1 )

 !!         CALL DCO_A1S_TAPE_PRINTER

          mmin = MINVAL(DCO_A1S_GET_VALUE(PRIVE%ADR(1)%P%R))
          mmax = MAXVAL(DCO_A1S_GET_VALUE(PRIVE%ADR(1)%P%R))
          print *,' DRV INFNANTEST ',
     $         .NOT. ALL(IEEE_IS_FINITE(PRIVE%ADR(1)%P%R)),
     $         DCO_A1S_GET_VALUE(mmin), DCO_A1S_GET_VALUE(mmax)
 
          PRINT *,'# COMPAD VALUE / JACOBIAN DCO_A1S  ', 
     $           'd ZF%R/d Z(i)'
          DO COMPAD_I=1, NPOIN2
             COMPAD_I2 = COMPAD_I
             IF ( NCSIZE > 0 ) COMPAD_I2 = MESH2d%KNOLG%I(COMPAD_I)
             WRITE(*,'(I6,4x,4(2X,E18.10e3))' )  
     $            COMPAD_I2, X(COMPAD_I),Y(COMPAD_I),
     $            ZF%R(COMPAD_I),  PRIVE%ADR(1)%P%R(COMPAD_I)
                IF ((COMPAD_I.GT.1).AND.(0.EQ.mod(COMPAD_I,81)))
     $              PRINT *
          ENDDO
          PRINT *,'# GARDNORM  :: ',SQRT(SUM(PRIVE%ADR(1)%P%R**2))
          PRINT *, '# COMPAD VALUE / JACOBIAN END DCO_A1S'
      END SUBROUTINE AD_TELEMAC3D_END


!!  include remaining (not defined so far) stubs
      include '../../../../sources/utils/ad/ad_telemac3d_begin.f'
!      include '../../../../sources/utils/ad/ad_telemac3d_end.f'
      include '../../../../sources/utils/ad/ad_telemac3d_initialisation_begin.f'
!      include '../../../../sources/utils/ad/ad_telemac3d_initialisation_end.f'
      include '../../../../sources/utils/ad/ad_telemac3d_main_after_lecdon_sisyphe.f'
      include '../../../../sources/utils/ad/ad_telemac3d_main_after_lecdon_telemac3d.f'
      include '../../../../sources/utils/ad/ad_telemac3d_main_finalize.f'
!      include '../../../../sources/utils/ad/ad_telemac3d_main_init.f'
      include '../../../../sources/utils/ad/ad_telemac3d_subiteration_begin.f'
      include '../../../../sources/utils/ad/ad_telemac3d_subiteration_end.f'
      include '../../../../sources/utils/ad/ad_telemac3d_timestep_begin.f'
      include '../../../../sources/utils/ad/ad_telemac3d_timestep_end.f'

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!   telemac3d.f here with AD-Stubs 
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

      include '../telemac3d.f'

#endif COMPAD    ! do that only for active compilation


!                       *********************
                        SUBROUTINE T3D_CORFON
!                       *********************
!
     &(SZF, ST1, ST2, ZF, T1, T2, X, Y, PRIVE, NPOIN2,
     & LISFON, MSK, MASKEL, MATR2D, MESH2D, S)
!
      USE BIEF
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NPOIN2, LISFON
      LOGICAL, INTENT(IN) :: MSK
      TYPE (BIEF_OBJ), INTENT(INOUT) :: SZF, ST1, ST2
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(INOUT) :: ZF, T1, T2 
      DOUBLE PRECISION, DIMENSION(NPOIN2), INTENT(IN) :: X,Y 
      TYPE (BIEF_OBJ),  INTENT(INOUT) :: PRIVE 
      TYPE (BIEF_OBJ),  INTENT(IN)    :: MASKEL
      TYPE (BIEF_OBJ),  INTENT(INOUT) :: MATR2D
      TYPE (BIEF_MESH), INTENT(INOUT) :: MESH2D
      TYPE (BIEF_OBJ),  INTENT(IN)    :: S
!
      INTEGER K,I
      LOGICAL MAS
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN2
        ZF(I) = MAX(-0.2D0,-0.0246875D0*(X(I)-10.D0)**2)
      ENDDO
!
!-----------------------------------------------------------------------
!
      IF(LISFON.GT.0) THEN
!
        MAS = .TRUE.
!
        CALL FILTER(SZF,MAS,ST1,ST2,MATR2D,'MATMAS          ',
     &              1.D0,S,S,S,S,S,S,MESH2D,MSK,MASKEL,LISFON)
!
      ENDIF
! 
      RETURN
      END  

