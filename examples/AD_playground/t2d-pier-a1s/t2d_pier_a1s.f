#ifdef COMPAD    ! do that only for active compilation

#include '../../../../sources/utils/ad/ad_dco_a1s_ti_marker_module.f'

      SUBROUTINE AD_TELEMAC2D_MAIN_INIT
          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE 
          PRINT *,'You called T2D_PIER_A1S AD_TELEMAC2D_MAIN_INIT.'
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
      END SUBROUTINE AD_TELEMAC2D_MAIN_INIT


      SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
          USE DCO_A1S_TI_MARKER_MODULE
          USE DECLARATIONS_TELEMAC2D
          IMPLICIT NONE
          PRINT *,'You called T2D_PIER_A1S AD_TELEMAC2D_INITIALIZE_END.'
          PRINT *,'  Start tape creation ... '
          CALL DCO_A1S_TAPE_CREATE(  )
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( CHESTR%R  )
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%X%R  )
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( MESH%Y%R  )
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( ZF%R  )
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          PRINT *,' CHESTR%R   TI  ', MAXVAL( CHESTR%R%j )
          PRINT *,' MESH%X%R   TI  ', MAXVAL( MESH%X%R%j )
          PRINT *,' MESH%Y%R   TI  ', MAXVAL( MESH%Y%R%j )
          PRINT *,' ZF%R       TI  ', MAXVAL( ZF%R%j )
          !  prepare tape index storage
          CALL DCO_A1S_TI_MARKER_SETUP( 4, NIT )
      END SUBROUTINE AD_TELEMAC2D_INITIALISATION_END
 

      SUBROUTINE AD_TELEMAC2D_TIMESTEP_BEGIN
          USE DECLARATIONS_TELEMAC2D
          USE DCO_A1S_TI_MARKER_MODULE
          IMPLICIT NONE
          PRINT *,'You called T2D_PIER_A1S ',
     $         'AD_TELEMAC2D_TIMESTEP BEGIN.'
          !  store tape indicees of inputs, here CHESTR, X, Y, ZF
          !   Assumption :  contiguous storage
          !   We store at the begin of the timestep, 
          !      time step counter is still NOT incremented 
          CALL DCO_A1S_TI_MARKER_STORE( 1,LT, CHESTR%R(1), SIZE(CHESTR%R,1) )
          CALL DCO_A1S_TI_MARKER_STORE( 2,LT, MESH%X%R(1), SIZE(MESH%X%R,1) )
          CALL DCO_A1S_TI_MARKER_STORE( 3,LT, MESH%Y%R(1), SIZE(MESH%Y%R,1) )
          CALL DCO_A1S_TI_MARKER_STORE( 4,LT, ZF%R(1),     SIZE(ZF%R,1) )
          ! simulate iterative behaviour for CHESTR in order to
          !  get adjoints of ZF wrt. to CHESTR at every time step
          !  would not be necessary with checkpoints
          CHESTR%R = CHESTR%R*1.D0
          MESH%X%R = MESH%X%R*1.D0
          MESH%Y%R = MESH%Y%R*1.D0
          ZF%R     = ZF%R*1.D0
      END SUBROUTINE AD_TELEMAC2D_TIMESTEP_BEGIN

      SUBROUTINE AD_TELEMAC2D_END
          USE IEEE_ARITHMETIC
          USE DECLARATIONS_SPECIAL
          USE DECLARATIONS_TELEMAC
          USE DECLARATIONS_TELEMAC2d
          USE INTERFACE_HERMES
          USE DCO_A1S_TI_MARKER_MODULE
          IMPLICIT NONE
          INTEGER              :: I, I1, I2, I3, I4, ierr, LTT, record
          LOGICAL :: firstvar = .FALSE.

          PRINT *,'You called T2D_PIER_A1S AD_TELEMAC2D_MAIN_FINALIZE .'
          CALL DCO_A1S_TAPE_REGISTER_OUTPUT_VARIABLE( V%R(1534)  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          CALL DCO_A1S_TAPE_ZERO_ADJOINTS
          CALL DCO_A1S_SET(V%R(1534), 1.D0, -1 )
!          CALL DCO_A1S_SET(V%R, 1.D0, -1 )
          CALL DCO_A1S_TAPE_INTERPRET_ADJOINT

!!!       get Adjoints of objective wrt. CHESTR at simulation begin
!!!         not so easy since we overwrite CHESTR at every 
!!!         timestep to store partial accumulates gradients too
!           OLD:   CALL DCO_A1S_GET( CHESTR%R, PRIVE%ADR(1)%P%R, -1 )
!!        FIRST: retrieve tape indicees of CHESTR at LT==0
          I1 = DCO_A1S_TI_MARKER_GET_FIRST(1,0)  !  TI of CHESTR%R(1)
          I2 = DCO_A1S_TI_MARKER_GET_SIZE(1,0)   !  SIZE 
!!        SECOND: extract adjoints from right place in tape and
!!                  store them in time step data 
          PRIVE%ADR(1)%P%R = DCO_A1S_GET_DERIVATIVE((/(I3,I3=I1,I1+I2)/))
          CALL PRINT_GNORM('CHESTR',CHESTR%R,PRIVE%ADR(1)%P%R,'AD_TELEMAC2D_END')

!!!       get Adjoints of objective wrt. MESH%X
          I1 = DCO_A1S_TI_MARKER_GET_FIRST(2,0)  !  TI of MESH%X%R(1)
          I2 = DCO_A1S_TI_MARKER_GET_SIZE(2,0)   !  SIZE 
          PRIVE%ADR(2)%P%R = DCO_A1S_GET_DERIVATIVE((/(I3,I3=I1,I1+I2)/))
          CALL PRINT_GNORM('MESH%X',MESH%X%R,PRIVE%ADR(2)%P%R,'AD_TELEMAC2D_END')

!!!       get Adjoints of objective wrt. MESH%Y
          I1 = DCO_A1S_TI_MARKER_GET_FIRST(3,0)  !  TI of MESH%Y%R(1)
          I2 = DCO_A1S_TI_MARKER_GET_SIZE(3,0)   !  SIZE 
          PRIVE%ADR(3)%P%R = DCO_A1S_GET_DERIVATIVE((/(I3,I3=I1,I1+I2)/))
          CALL PRINT_GNORM('MESH%Y',MESH%Y%R,PRIVE%ADR(3)%P%R,'AD_TELEMAC2D_END')

!!!       get Adjoints of objective wrt. ZF
          I1 = DCO_A1S_TI_MARKER_GET_FIRST(4,0)  !  TI of ZF%R(1)
          I2 = DCO_A1S_TI_MARKER_GET_SIZE(4,0)   !  SIZE 
          PRIVE%ADR(4)%P%R = DCO_A1S_GET_DERIVATIVE((/(I3,I3=I1,I1+I2)/))
          CALL PRINT_GNORM('ZF',ZF%R,PRIVE%ADR(4)%P%R,'AD_TELEMAC2D_END')


!!!     WRITE ADJOINTS TO RESULT FILE
!!!
!!!       JR: initialise write-time-step-counter
!!!           First (initial) state is record 0 !!!!
          record = -1
!!!
!!!       JR: loop over all timesteps, who has to be written is selected 
!!!            by bief_desimp via LEOPRD
!!!
          DO i=0, NIT, 1
!!!
!!!         JR: setting AT and LT correctly seems to be neccessary
!!!
            AT = i*DT
            LT = i
!!!
!!!         JR: Check if here ist something to write  
!!!               logic as in bief_desimp.f line 106 ff
!!!
            LTT=(LT/LEOPRD)*LEOPRD
            IF(LT.NE.0) THEN
               IF( LT.NE.LTT .OR. LT.LT.PTINIG ) CYCLE
            END IF
!!!
!!!         JR: increase write-time-step-counter
!!!
            record = record+1
!!!       
!!!         JR:  extract adjoints from right place 
!!!
            DO I1 = 1, 4 
!!!                retrieve tape indicees of variables at LT
               I2 = DCO_A1S_TI_MARKER_GET_FIRST(I1,LT)  !  TI of variable
               I3 = DCO_A1S_TI_MARKER_GET_SIZE( I1,LT)   !  SIZE 
!!!  debug
               CALL DCO_A1S_TI_MARKER_PRINT(I1)
               PRINT *,'  INDs ', I1, I2, I3, I4
               PRINT *,'  SIZE ', SIZE( PRIVE%ADR(I1)%P%R), I3
!!!                extract adjoints from right place in tape
               PRIVE%ADR(I1)%P%R = DCO_A1S_GET_DERIVATIVE((/(I4,I4=I2,I2+I3)/))
!!!               
            END DO
!!!
!!!         JR: write to file finally via HERMES routine ADD_DATA
!!!            Thanks to Yoann!
!!!   
            DO I1 = 1, 4
!!!            JR : Compute index of variable to find name
!!!                   comes from point_telemac2d.f 
!!!                   search for
!!!                     COMPUTES THE BLOCK WHICH CONNECTS A VARIABLE NAME
               I2 = 22 + I1
!!!
!!!            JR: check for first var writing
!!!
               firstvar = I2 .EQ. 1
!!!
!!!            JR: debug stuff
!!!
               PRINT *, 'LT : ', LT, 'record : ',record,'I2 : ',I2, 
     $             '  NAME :' , TEXTE(i2),  
     $             '   Norm: ', SQRT(SUM(PRIVE%ADR(I1)%P%R**2))
               PRINT *,'  ADD_DATA(',T2D_FILES(T2DRES)%FMT,',',
     $             T2D_FILES(T2DRES)%LU,',',
     $             TEXTE(I2),',', AT,',', record,',', firstvar,',', 
     $             '...',',',NPOIN,',ierr)'
!!!
!!!            JR: do the writing now
!!!
               CALL ADD_DATA(T2D_FILES(T2DRES)%FMT, 
     $             T2D_FILES(T2DRES)%LU,
     $             TEXTE(I2), AT, record, firstvar, 
     $             PRIVE%ADR(I1)%P%R,NPOIN,ierr)
                PRINT *,'   IERR ', ierr
            END DO
            PRINT *,'------------------------------'
          END DO

        CONTAINS
 
          SUBROUTINE PRINT_SENS( VNAME, VAL, SENS, RNAME )
              USE DECLARATIONS_TELEMAC2D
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
     $                COMPAD_I2, X(COMPAD_I2),Y(COMPAD_I2),VAL(COMPAD_I2),
     $                SENS(COMPAD_I2)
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

#endif !  COMPAD

