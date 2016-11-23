#ifdef COMPAD    ! do that only for active compilation

      MODULE DCO_A1S_TI_MARKER_MODULE
        USE DCO_A1S_COMMON
        IMPLICIT NONE
        TYPE DCO_A1S_TI_MARKER_ELEM
           INTEGER(DCO_A1S_TAPE_IKND)     :: frst, size
!           INTEGER                        :: tstp
        END type DCO_A1S_TI_MARKER_ELEM
        TYPE DCO_A1S_TI_MARKER_TYPE
           TYPE(DCO_A1S_TI_MARKER_ELEM), DIMENSION(:), ALLOCATABLE  :: data 
        END type DCO_A1S_TI_MARKER_TYPE
      CONTAINS
        SUBROUTINE DCO_A1S_TI_MARKER_SETUP( TIM, NIT )
          TYPE(DCO_A1S_TI_MARKER_TYPE) :: TIM
          INTEGER, INTENT(IN)          :: NIT
          PRINT *,'DCO_A1S_TI_MARKER_SETUP( ', NIT,' )'
          IF ( NIT < 0 ) THEN
             PRINT *,'ERROR: DCO_A1S_TI_MARKER_SETUP :: NIT (',
     $            NIT,') < 0 !!'
             STOP
          END IF
          ALLOCATE( TIM%data(0:NIT))
          TIM%data = DCO_A1S_TI_MARKER_ELEM(0,0)
        END SUBROUTINE DCO_A1S_TI_MARKER_SETUP
        SUBROUTINE DCO_A1S_TI_MARKER_CLEAN( TIM )
          TYPE(DCO_A1S_TI_MARKER_TYPE) :: TIM
          DEALLOCATE( TIM%data )
        END SUBROUTINE DCO_A1S_TI_MARKER_CLEAN
        SUBROUTINE DCO_A1S_TI_MARKER_STORE( TIM, tstp, frst, size )
          TYPE(DCO_A1S_TI_MARKER_TYPE) :: TIM
          INTEGER,                     INTENT(IN)  :: tstp
          INTEGER(DCO_A1S_TAPE_IKND),  INTENT(IN)  :: frst, size
          TIM%data(tstp) = DCO_A1S_TI_MARKER_ELEM( frst, size )
        END SUBROUTINE DCO_A1S_TI_MARKER_STORE
        SUBROUTINE DCO_A1S_TI_MARKER_GET( TIM, tstp, frst, size )
          TYPE(DCO_A1S_TI_MARKER_TYPE),INTENT(IN) :: TIM
          INTEGER,                     INTENT(IN)  :: tstp
          INTEGER(DCO_A1S_TAPE_IKND),  INTENT(OUT)  :: frst, size
          frst  = TIM%data(tstp)%frst
          size  = TIM%data(tstp)%size
        END SUBROUTINE DCO_A1S_TI_MARKER_GET
        SUBROUTINE DCO_A1S_TI_MARKER_LIST( TIM )
          TYPE(DCO_A1S_TI_MARKER_TYPE),INTENT(IN)  :: TIM
          INTEGER                                  :: i
          PRINT *,'TIMdata  : ',SIZE(TIM%data,1),' elements'
          DO i = 0, SIZE(TIM%data)-1
             PRINT *,'TIMdata ',i,' : ', TIM%data(i)%frst,
     $            ' -> ',TIM%data(i)%frst+TIM%data(i)%size,
     $            '  ( ',TIM%data(i)%size,' )'
          END DO
        END SUBROUTINE DCO_A1S_TI_MARKER_LIST
      END MODULE DCO_A1S_TI_MARKER_MODULE

      MODULE MY_A1S_TI_MARKER_MODULE
        USE DCO_A1S_TI_MARKER_MODULE
        IMPLICIT NONE
        PRIVATE
        PUBLIC :: MYTIMARK
        PUBLIC :: MYTIMARK_SETUP, MYTIMARK_CLEAN
        PUBLIC :: MYTIMARK_STORE, MYTIMARK_GET
        PUBLIC :: MYTIMARK_GET_FIRST, MYTIMARK_GET_SIZE
        PUBLIC :: MYTIMARK_LIST
        TYPE(DCO_A1S_TI_MARKER_TYPE), DIMENSION(:), ALLOCATABLE :: MYTIMARK
      CONTAINS
        SUBROUTINE MYTIMARK_SETUP( NTIM, NIT )
          INTEGER, INTENT(IN)          :: NTIM
          INTEGER, INTENT(IN)          :: NIT
          INTEGER                      :: i
          PRINT *,'Called : MYTIMARK_SETUP(',NTIM,',',NIT,')'
          IF ( NTIM < 1 ) THEN
             PRINT *,'ERROR: MYTIMARK_SETUP :: NTIM (',
     $            NTIM,') < 1 !!'
             STOP
          END IF
          IF ( NIT < 0 ) THEN
             PRINT *,'ERROR: MYTIMARK_SETUP :: NIT (',
     $            NIT,') < 0 !!'
             STOP
          END IF
          ALLOCATE( MYTIMARK(NTIM) )
          DO i = 1, NTIM
             CALL DCO_A1S_TI_MARKER_SETUP( MYTIMARK(i), NIT )
          END DO
        END SUBROUTINE MYTIMARK_SETUP
        SUBROUTINE MYTIMARK_CLEAN( )
          INTEGER                      :: i
          PRINT *,'Called : MYTIMARK_CLEAN '
          DO i = 1, SIZE(MYTIMARK)
             CALL DCO_A1S_TI_MARKER_CLEAN( MYTIMARK(i) )
          END DO
          IF ( ALLOCATED( MYTIMARK ) ) DEALLOCATE( MYTIMARK )
        END SUBROUTINE MYTIMARK_CLEAN
        SUBROUTINE MYTIMARK_STORE( TIM, tstp, frst, size )
          INTEGER,                     INTENT(IN)  :: TIM,tstp
          INTEGER(DCO_A1S_TAPE_IKND),  INTENT(IN)  :: frst, size
          PRINT *,'Called : MYTIMARK_STORE(',TIM,',',tstp,',',frst,',',size,')'
          CALL DCO_A1S_TI_MARKER_STORE( MYTIMARK(TIM), tstp, frst, size )
        END SUBROUTINE MYTIMARK_STORE
        SUBROUTINE MYTIMARK_GET( TIM, tstp, frst, size )
          INTEGER,                     INTENT(IN)   :: TIM, tstp
          INTEGER(DCO_A1S_TAPE_IKND),  INTENT(OUT)  :: frst, size
          CALL DCO_A1S_TI_MARKER_GET( MYTIMARK(TIM), tstp, frst, size )
          PRINT *,'Called : MYTIMARK_GET(',TIM,',',tstp,',->',frst,',->',size,')'
        END SUBROUTINE MYTIMARK_GET
        FUNCTION MYTIMARK_GET_FIRST( TIM, tstp ) RESULT(res)
          INTEGER,                     INTENT(IN)   :: TIM, tstp
          INTEGER(DCO_A1S_TAPE_IKND)                :: frst, size
          INTEGER(DCO_A1S_TAPE_IKND)                :: res
          CALL DCO_A1S_TI_MARKER_GET( MYTIMARK(TIM), tstp, frst, size )
          res = frst
          !!PRINT *,'Called : MYTIMARK_GET_FIRST(',TIM,',',tstp,') ->',res
        END FUNCTION MYTIMARK_GET_FIRST
        FUNCTION MYTIMARK_GET_SIZE( TIM, tstp ) RESULT(res)
          INTEGER,                     INTENT(IN)   :: TIM, tstp
          INTEGER(DCO_A1S_TAPE_IKND)                :: frst, size
          INTEGER(DCO_A1S_TAPE_IKND)                :: res
          CALL DCO_A1S_TI_MARKER_GET( MYTIMARK(TIM), tstp, frst, size )
          res = size
          !!PRINT *,'Called : MYTIMARK_GET_FIRST(',TIM,',',tstp,') ->',res
        END FUNCTION MYTIMARK_GET_SIZE
        SUBROUTINE MYTIMARK_LIST( TIM )
          INTEGER, INTENT(IN)                       :: TIM
          CALL DCO_A1S_TI_MARKER_LIST( MYTIMARK(TIM) )
        END  SUBROUTINE MYTIMARK_LIST
      END MODULE MY_A1S_TI_MARKER_MODULE

      SUBROUTINE AD_SISYPHE_MAIN_INIT
          USE DECLARATIONS_SISYPHE
          IMPLICIT NONE 
          PRINT *,'You called BOSSE AD_SISYPHE_MAIN_INIT.'
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
      END SUBROUTINE AD_SISYPHE_MAIN_INIT


      SUBROUTINE AD_SISYPHE_INITIALISATION_END
          USE INTERFACE_SISYPHE, EX_SISYPHE => SISYPHE
          USE BIEF
          USE DECLARATIONS_TELEMAC
          USE DECLARATIONS_SISYPHE
          USE INTERFACE_HERMES
          USE DECLARATIONS_SPECIAL
          USE MY_A1S_TI_MARKER_MODULE
          IMPLICIT NONE
          INTEGER  :: I
          PRINT *,'You called BOSSE AD_SISYPHE_INITIALIZE_END.'
          PRINT *,'  Start tape creation ... '
          CALL DCO_A1S_TAPE_CREATE(  )
          CALL DCO_A1S_TAPE_SWITCH_TO_ACTIVE
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( CHESTR%R  )
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          !  prepare tape index storage
          CALL MYTIMARK_SETUP( 1, NIT )
          !  store time step input indicees
          !   will probably be overwritten in LOOPRECORDS_BEGIN 
          !   at first time step  (LT==0)  
          CALL MYTIMARK_STORE( 1,0, CHESTR%R(1)%j, SIZE(CHESTR%R,1) )
          ! add dummy data to PRIVE 1
          DO I = 1, 4
             IF ( ASSOCIATED( PRIVE%ADR(i)%P ) ) THEN
                PRIVE%ADR(i)%P%R = -111.d0
             END IF
          END DO
      END SUBROUTINE AD_SISYPHE_INITIALISATION_END

      SUBROUTINE AD_SISYPHE_LOOPRECORDS_BEGIN
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          USE MY_A1S_TI_MARKER_MODULE
          IMPLICIT NONE
          PRINT *,'You called BOSSE AD_SISYPHE_LOOPRECORDS_BEGIN. LT=',LT
          !  store time step input indicees
          CALL MYTIMARK_STORE( 1,LT, CHESTR%R(1)%j, SIZE(CHESTR%R,1) )
          ! simulate iterative behaviour for CHESTR
          CHESTR%R = CHESTR%R*1.D0
        END SUBROUTINE AD_SISYPHE_LOOPRECORDS_BEGIN

!!$      SUBROUTINE AD_SISYPHE_LOOPRECORDS_END
!!$          USE IEEE_ARITHMETIC
!!$          USE DECLARATIONS_SISYPHE
!!$          IMPLICIT NONE
!!$          PRINT *,'You called BOSSE  AD_SISYPHE_LOOPRECORDS_END .'
!!$      END SUBROUTINE AD_SISYPHE_LOOPRECORDS_END
!!$      SUBROUTINE AD_SISYPHE_TIMESTEP_BEGIN
!!$          USE DECLARATIONS_SISYPHE
!!$          USE BIEF
!!$!          USE DECLARATIONS_TELEMAC
!!$          USE INTERFACE_SISYPHE, ONLY: SISYPHE
!!$          USE MY_A1S_TI_MARKER_MODULE
!!$          IMPLICIT NONE
!!$          PRINT *,'You called BOSSE AD_SISYPHE_TIMESTEP_BEGIN.'
!!$          !  store time step input indicees
!!$          CALL MYTIMARK_STORE( 1,0, CHESTR%R(1)%j, SIZE(CHESTR%R,1) )
!!$        END SUBROUTINE AD_SISYPHE_TIMESTEP_BEGIN

!      include '../../sisyphe_halo_checker.f90'

      SUBROUTINE AD_SISYPHE_END
          USE IEEE_ARITHMETIC
!          USE INTERFACE_SISYPHE, EX_SISYPHE => SISYPHE
          USE BIEF
          USE DECLARATIONS_TELEMAC
          USE DECLARATIONS_SISYPHE
          USE INTERFACE_HERMES
          USE DECLARATIONS_SPECIAL
!          USE SISYPHE_HALO_CHECKER
          USE MY_A1S_TI_MARKER_MODULE
          IMPLICIT NONE
          INTEGER                  :: COMPAD_I, I1, I2, I3
          INTEGER                  :: GN2S ! Global Node id to Seed
          CHARACTER(LEN=128)       :: msg
          LOGICAL, DIMENSION(4)    :: write_prive

          PRINT *,'You called BOSSE AD_SISYPHE_MAIN_FINALIZE .'
          
          ! simulate iterative behaviour for CHESTR
          CHESTR%R = CHESTR%R*1.D0
          !  store time step input indicees
          CALL MYTIMARK_STORE( 1,LT, CHESTR%R(1)%j, SIZE(CHESTR%R,1) )

          CALL DCO_A1S_TAPE_REGISTER_OUTPUT_VARIABLE( ZF%R  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          CALL DCO_A1S_TAPE_ZERO_ADJOINTS

          CALL DCO_A1S_SET(ZF%R,1.D0, -1 )

!!          GN2S = 122    !  Global Node id to Seed
          GN2S = 127    !  Global Node id to Seed
         
c$$$          ! search for Global Node id to Seed in local nodes
          
c$$$          DO COMPAD_I=1, NPOIN
c$$$             COMPAD_I2 = COMPAD_I
c$$$             IF ( NCSIZE > 0 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
c$$$             IF( COMPAD_I2 .EQ. GN2S ) THEN 
c$$$                CALL DCO_A1S_SET(ZF%R(COMPAD_I),
c$$$     $               1.D0/SISYPHE_HALO_NODE_FREQENCY(GN2S), -1 )
c$$$                CALL DCO_A1S_GET(ZF%R(COMPAD_I),mmin,-1)
c$$$                PRINT *,' :::AMPI GN2S ',gn2s,' found at ', COMPAD_I,
c$$$     $               ' seed ', mmin
c$$$             ENDIF
c$$$          END DO
!          DO COMPAD_I=1, NPOIN
!             COMPAD_I2 = COMPAD_I
!             CALL DCO_A1S_SET(ZF%R(COMPAD_I2),
!     $            1.D0/SISYPHE_HALO_LOCAL_NODE_FREQENCY(COMPAD_I2), -1 )
!          END DO

          CALL DCO_A1S_TAPE_INTERPRET_ADJOINT

!!!       get Adjoints of ZF wrt. CHESTR at simulation begin
!!!         not so easy sinc we overwrite CHESTR at every 
!!!         timestep to store partial accumulates gradients too
!           OLD:   CALL DCO_A1S_GET( CHESTR%R, PRIVE%ADR(1)%P%R, -1 )
!!        FIRST: retrieve tape indicees of CHESTR at LT==0
          I1 = MYTIMARK_GET_FIRST(1,0)  !  TI of CHESTR%R(1)
          I2 = MYTIMARK_GET_SIZE(1,0)   !  SIZE 
!!        SECOND: extract adjoints from right place
          PRIVE%ADR(1)%P%R = DCO_A1S_GET_ADJOINT((/(I3,I3=I1,I1+I2)/))

!          CALL PRINT_SENS( 'ZF', ZF%R, PRIVE%ADR(1)%P%R,
!     $         'AD_TELEMAC2D_END' )
          CALL PRINT_GNORM( 'ZF', ZF%R, PRIVE%ADR(1)%P%R,
     $         'AD_TELEMAC2D_END' )
          PRINT *,'   NIT :: ', NIT

          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          CALL MYTIMARK_LIST(1)

!!!       JR Figure out if we can/need to write PRIVE fields 
          write_prive = .FALSE.
          DO I2 = 1, 4
!!!
!!!          JR : Compute index of variable to find name
!!!               comes from point_sisyphe.f 
!!!               search for
!!!                  PRIVE: FROM 29+(NOMBLAY+4)*NSICLA+2*NOMBLAY
!!!
             I1 =NSICLA*(NOMBLAY+4)+2*NOMBLAY+28+I2
             PRINT *,'PRIVE ',I2,'INDEX ', I1
             PRINT *,'PRIVE ',I2,'NAME  ', TEXTE(I1)
             IF ( SORLEO(I1) .AND. ASSOCIATED(PRIVE%ADR(I2)%P) ) THEN 
                write_prive(i2) = .TRUE.
                PRINT *,'PRIVE ',I2,' GRAPHOUT   TRUE '
             ElSE
                PRINT *,'PRIVE ',I2,' GRAPHOUT   FALSE '
             END IF                
          END DO

          DO COMPAD_I = 0, NIT !, 0, -1 
!!!   
!!!          JR: setting AT and LT correctly seems to be neccessary
!!!
             AT0 = COMPAD_I*DT
             LT = COMPAD_I
!!!
!!!          JR: retrieve tape indicees
!!!
             I1 = MYTIMARK_GET_FIRST(1,COMPAD_I)
             I2 = MYTIMARK_GET_SIZE(1,COMPAD_I)

             WRITE(*,*) '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!'
             WRITE(*,*) ' WRITE ADJOINTS  TS : ' ,COMPAD_I, ' AT0: ', AT0
             PRINT *,' TS : ',COMPAD_I,'  TIMARK: ',I1,':',I2
!!!
!!!           JR  get adjoints from within tape
!!!
             PRIVE%ADR(1)%P%R = DCO_A1S_GET_ADJOINT((/(I3,I3=I1,I1+I2)/))
             PRIVE%ADR(4)%P%R = 1e7*DCO_A1S_GET_ADJOINT((/(I3,I3=I1,I1+I2)/))

             WRITE(msg,*) 'TSADJ',LT 
             CALL PRINT_GNORM( msg, ZF%R, PRIVE%ADR(1)%P%R, msg )
!             CALL PRINT_SENS( msg, ZF%R, PRIVE%ADR(1)%P%R, msg )
!!!
!!!          JR: write to file finally via HERMES routine ADD_DATA
!!!              Thanks to Yoann!
!!!   
             DO I1 = 1, 4
                IF ( write_prive(i1) ) THEN
                   I2 = NSICLA*(NOMBLAY+4)+2*NOMBLAY+28 + I1
                   CALL ADD_DATA(SIS_FILES(SISRES)%FMT, 
     $                  SIS_FILES(SISRES)%LU,
     $                  TEXTE(I2), AT0, LT, .FALSE., 
     $                  PRIVE%ADR(I1)%P%R,NPOIN,i3)
                END IF
             END DO
          END DO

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

              WRITE (*,'(A,A,A)',ADVANCE='NO') '# GRAD NORM ',TRIM(VNAME),' :: '
              PRINT *, SQRT(SUM(SENS**2))
              END SUBROUTINE PRINT_GNORM

      END SUBROUTINE AD_SISYPHE_END


#endif !  COMPAD 



C                       *************************
                        SUBROUTINE CONDIM_SISYPHE
C                       *************************
C
     * (U      , V       , QU    , QV   , H    , ZF , Z ,
     *  ESOMT  , THETAWR ,  Q    , HWR  , TWR  , 
     *  X      , Y       , NPOIN , AT   , PMAREE)
C
C ATTENTION MODIF CONDIM MAI 2006
C LES VARIABLES U et V,  H, doivent être  définies 
C               ZF
C LES AUTRES SONT OPTIONNELLES 
C***********************************************************************
C SISYPHE VERSION 5.3                             E. PELTIER    11/09/95
C                                                 C. LENORMANT
C                                                 J.-M. HERVOUET
C                                                
C COPYRIGHT EDF-DTMPL-SOGREAH-LHF-GRADIENT      
C***********************************************************************
C
C     FONCTION  : VALEURS IMPOSEES
C                         - DU DEBIT VECTORIEL          QU, QV
C                         - DE LA HAUTEUR D'EAU         H
C                         - DE LA COTE DU FOND          ZF
C                         - DE LA SURFACE LIBRE         Z
C                         - DE L'EVOLUTION TOTALE       ESOMT
C                         - DU DEBIT                    Q
C                         - DE LA HAUTEUR DE HOULE      HW
C                         - DE LA PERIODE DE HOULE      TW
C                         - DE L'ANGLE D'ATTAQUE DE LA HOULE (PAR RAPPORT A L'AXE OY)
C                                                       THETAW
C
C      FUNCTION :       IMPOSED VALUES OF
C                         -  DEPTH-AVERAGED FLOW RATE  (X,Y) 
C                                              QU, QV
C                         -   WATER DEPTH               H
C                         -   BOTTOM ELEVATION          ZF
C                         -   FREE SURFACE              Z
C                         -   TOTAL BED VOLUTION        ESOMT
C                         -   FLOW RATE                 Q
C                         -   WAVE HEIGHT               HWR
C                         -   WAVE PERIOD               TWR
C                         -   WAVE DIRECTION      (with axis Oy)
C                                                       THETAWR      
C 
C-----------------------------------------------------------------------
C                             ARGUMENTS
C .________________.____.______________________________________________
C |      NOM       |MODE|                   ROLE
C |________________|____|______________________________________________
C |   U , V        |<-- | FLOW VELOCITY COORDINATES
C |   QU , QV      |<-- | FLOW RATE COORDINATES
C |   H            |<-->| WATER DEPTH
C |   ZF           |<-->| BED ELEVATION
C |   Z            |<-->| FREE SURFACE
C |   ESOMT        |<-->| TOTAL BED EVOLUTION
C |   Q            |<-->| FLOW RATE
C |   HW           |<-->| WAVE HEIGHT (M)
C |   TW           |<-->| WAVE PERIOD (S)
C |   TETHAW       |<-->| WAVE ANGLE (DEG)
C |   X,Y          | -->| COORDINATES
C |   NPOIN        | -->| NUMBER OF 2D POINTS
C |   AT           | -->| TIME
C |   PMAREE       | -->| TIDAL PERIOD
C |________________|____|______________________________________________
C MODE : -->(INPUT ), <--(RESULT), <-->(MODIFIED VARIABLE)
C-----------------------------------------------------------------------
C CALLED BY SUBROUTINE  : SISYPHE
C 
C***********************************************************************
C
      USE BIEF
      USE DECLARATIONS_SISYPHE, ONLY: HW,TW,THETAW
#ifdef COMPAD_MPI
C      USE MPI
#endif COMPAD_MPI

C
      IMPLICIT NONE
C
C
C+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
C
      INTEGER, INTENT(IN)::NPOIN 
C
      DOUBLE PRECISION, INTENT(IN):: X(NPOIN),Y(NPOIN)
      DOUBLE PRECISION, INTENT(IN):: AT , PMAREE 
C sediment 
      DOUBLE PRECISION, INTENT(INOUT) ::  ZF(NPOIN)
      DOUBLE PRECISION, INTENT (INOUT)::  ESOMT(NPOIN)
C hydrodynamics
      DOUBLE PRECISION, INTENT(INOUT):: Z(NPOIN) , H(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT):: U(NPOIN) , V(NPOIN)
      DOUBLE PRECISION, INTENT (INOUT)::QU(NPOIN), QV(NPOIN), Q(NPOIN)
C waves 
      DOUBLE PRECISION, INTENT (INOUT):: HWR(NPOIN) , TWR(NPOIN)
      DOUBLE PRECISION, INTENT (INOUT):: THETAWR(NPOIN)
!RK
      double precision pi, B
      integer i
C
C+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
C
C      INTEGER I
C-----------------------------------------------------------------------
C
C  INITIALIZATION OF VARIABLES NOT READ IN RESULTS FILE
C   (REPLACEMENT OF VALUES READ IN RESULTS FILE)
C
C     ------------------------
C     THE USER SHOULD BE AWARE 
C     ++++++++++++++++++++++++
C
C     SUBROUTINE CONDIM_SISYPHE IS CALLED AT EACH TIME STEP 
C     IN ORDER TO IMPOSE A VARIABLE FORCING
C     (TIDAL CURRENT, FOR EXAMPLE)
C    
C     IT IS NOT SUFFICIENT TO PRESCRIBE THE FLOW RATE
C     THE MAIN VARIABLES ARE NOW THE 2D FLOW VELOCITY FIELD
C     AND THE FLOW DEPTH
C
C-----------------------------------------------------------------------
C  
C     WAVES, EXAMPLE WITH NO WAVES:
C
C     AMPLITUDE = 0
!     CALL OS('X=0     ',X=HW)
C     PERIOD = 1 S
!     CALL OS('X=C     ',X=TW,C=1.D0)
C     ANGLE = 0
!     CALL OS('X=0     ',X=THETAW)
C
C     AFTER SETTING HWR, TWR AND THETAWR, PLEASE ADD:
C
!     HW%TYPR    ='Q'
!     TW%TYPR    ='Q'
!     THETAW%TYPR='Q'
C
C     TO ENABLE THE CONTROL OF WAVE DATA
C
C-----------------------------------------------------------------------
C                                                
      DO 1 I=1,NPOIN                                                            
         QU(I)=.25D0                                                            
 
         Q(I)=.25D0                                                             

 
         ESOMT(I)=0.D0                                                          
         QV(I)=0.D0                                                             
         Z(I)=.6D0                                                              
         ZF(I)=0.D0                                                             
   1  CONTINUE                                                                  
      PI=3.1416D0             
      B = 1.1D0                                                  
      DO 2 I=1,NPOIN                                                            
         IF (X(I) .GE. 2.D0 .AND. X(I) .LE. 10.D0) THEN                        
         ZF(I)=.1D0*DSIN(PI*(X(I)-  2.D0)/  8.D0)
     ,        *DSIN(PI*(X(I)-  2.D0)/  8.D0)                                    
                                       
         END IF                                                                 
         H(I)=Z(I)-ZF(I)                                                        
C
         U(I) = Q(I)/ H(I)
         V(I) = 0.D0
   2  CONTINUE   

      RETURN
      END SUBROUTINE CONDIM_SISYPHE
