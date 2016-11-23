#ifdef COMPAD    ! do that only for active compilation
      SUBROUTINE AD_SISYPHE_INITIALISATION_END
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          IMPLICIT NONE
          PRINT *,'You called BOSSE AD_SISYPHE_INITIALIZE_END.'
          PRINT *,'  Initialize tangents ... '
          CALL DCO_T1S_SET( CHESTR%R, 1.D0, 1 )
          PRINT *,'# GRAD NORM  CHESTR after seeding :: ',
     $         SQRT(SUM(CHESTR%R%d**2))

!! set breakpoint in gdb to find violations:
!!!!
!!  catch all violations  (DERIV,VALUE,IEEE)
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break
!!!! jump to operation that causes violation 
!!!!   up 6
!!!!
!!  catch specific violations
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break_deriv
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break_value
!!!!   break dco_t1s_rc_module_MP_dco_t1s_check_break_ieee
!!!! jump to operation that causes violation 
!!!!   up 5

!  RANGE CHECK for TANGENTS und VALUES
! DCO_T1S_CHECK_DERIV_SETUP  DCO_T1S_CHECK_VALUE_SETUP
! 1: test ein / ausschalten
! 2,3: Grenzen
! 4: Teste Betrag des Wertes 
! 5: immer was ausgeben (.true.) nur ausgabe, wenn was schief geht (.false.)
! 6: warte auf INTEGER input 
! 7: IOC  iochannel für ausgabe
! 8: check_tellwhat
          CALL DCO_T1S_CHECK_DERIV_SETUP( .TRUE.  , -1.01D0, 1.01D0,
     $         .TRUE. , .TRUE., .FALSE.  ) !, 6, .FALSE. )
!          CALL DCO_T1S_CHECK_DERIV_SETUP( .TRUE.  , -1.D-3, 1.D-3, 
!     $         .TRUE. , .FALSE., .FALSE. ) !, 6, .FALSE. )

          CALL DCO_T1S_CHECK_VALUE_SETUP( .TRUE.  , -1.01D0, 1.01D0,
     $         .TRUE. , .FALSE., .FALSE. ) !, 6, .FALSE. )
!          CALL DCO_T1S_CHECK_VALUE_SETUP( .TRUE.  , -1.01D0, 1.01D0, 
!     $         .TRUE. , .FALSE., .FALSE. ) !, 6, .FALSE. )

! CHECK for non finite IEEE values (INF,NAN, etc )
! DCO_T1S_CHECK_IEEE_SETUP
! 1: test ein / ausschalten
!  SUBROUTINE DCO_T1S_CHECK_IEEE_SETUP( nonfinite,   &
!       &     printall, wait, ioc, tell )
! 2: immer was ausgeben (.true.) nur ausgabe, wenn was schief geht (.false.)
! 3: warte auf INTEGER input 
! 4: IOC  iochannel für ausgabe
! 5: check_tellwhat
          CALL DCO_T1S_CHECK_IEEE_SETUP( .TRUE., .TRUE., .TRUE. ) ! , 6, .FALSE. )


      END SUBROUTINE AD_SISYPHE_INITIALISATION_END

      SUBROUTINE AD_SISYPHE_TIMESTEP_BEGIN
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          IMPLICIT NONE
!          PRINT *,'You called BOSSE AD_SISYPHE_TIMESTEP_END.'
          PRINT *,'# GRAD NORM  ZF at TS begin :: ',
     $         SQRT(SUM(ZF%R%d**2))
      END SUBROUTINE AD_SISYPHE_TIMESTEP_BEGIN
      SUBROUTINE AD_SISYPHE_TIMESTEP_END
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          IMPLICIT NONE
!          PRINT *,'You called BOSSE AD_SISYPHE_TIMESTEP_END.'
          PRINT *,'# GRAD NORM  ZF at TS end   :: ',
     $         SQRT(SUM(ZF%R%d**2))
      END SUBROUTINE AD_SISYPHE_TIMESTEP_END
      SUBROUTINE AD_SISYPHE_LOOPRECORDS_BEGIN
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          IMPLICIT NONE
!          PRINT *,'You called BOSSE AD_SISYPHE_LOOPRECORDS_END.'
          PRINT *,'# GRAD NORM  ZF at LR begin :: ',
     $         SQRT(SUM(ZF%R%d**2))
      END SUBROUTINE AD_SISYPHE_LOOPRECORDS_BEGIN
      SUBROUTINE AD_SISYPHE_LOOPRECORDS_END
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          IMPLICIT NONE
!          PRINT *,'You called BOSSE AD_SISYPHE_LOOPRECORDS_END.'
          CALL DCO_T1S_GET( ZF%R, PRIVE%ADR(1)%P%R, 1 )
          PRINT *,'# GRAD NORM  ZF at LR end   :: ',
     $         SQRT(SUM(ZF%R%d**2))
      END SUBROUTINE AD_SISYPHE_LOOPRECORDS_END


!      include '../../sisyphe_halo_checker.f90'


      SUBROUTINE AD_SISYPHE_END
          USE IEEE_ARITHMETIC
          USE DECLARATIONS_SISYPHE
!          USE SISYPHE_HALO_CHECKER
          IMPLICIT NONE
          DOUBLE PRECISION         :: mmin, mmax
          INTEGER                  :: COMPAD_I, COMPAD_I2
          INTEGER                  :: GN2S ! Global Node id to Seed

          PRINT *,'# GRAD NORM  CHESTR at SIS end :: ',
     $         SQRT(SUM(CHESTR%R%d**2))

          PRINT *,'You called BOSSE AD_SISYPHE_MAIN_FINALIZE .'

          CALL DCO_T1S_GET( ZF%R, PRIVE%ADR(1)%P%R, 1 )

          mmin = MINVAL(DCO_T1S_GET_VALUE(PRIVE%ADR(1)%P%R))
          mmax = MAXVAL(DCO_T1S_GET_VALUE(PRIVE%ADR(1)%P%R))
          print *,' DRV INFNANTEST ',
     $         .NOT. ALL(IEEE_IS_FINITE(PRIVE%ADR(1)%P%R)),
     $         DCO_T1S_GET_VALUE(mmin),  DCO_T1S_GET_VALUE(mmax)
 
          PRINT *,'# GRAD NORM  ZF at the end :: ',
     $         SQRT(SUM(ZF%R%d**2))

          CALL PRINT_SENS( 'ZF', ZF%R, PRIVE%ADR(1)%P%R,
     $         'AD_TELEMAC2D_END' )

        CONTAINS
 
          SUBROUTINE PRINT_SENS( VNAME, VAL, SENS, RNAME )
              USE DECLARATIONS_SISYPHE
              CHARACTER(LEN=*), INTENT(IN)               :: VNAME 
              DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: VAL 
              DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: SENS 
              CHARACTER(LEN=*), INTENT(IN)               :: RNAME 
              INTEGER                        :: COMPAD_I, COMPAD_I2
              
              PRINT*,'# COMPAD VALUE/JACOBIAN ',VNAME,'   :: i x y ', 
     $             VNAME, ' SENS  [', RNAME, ']'
              DO COMPAD_I = LBOUND(VAL,1), UBOUND(VAL,1) !! 1, NPOIN
                 COMPAD_I2 = COMPAD_I
                 IF ( NCSIZE > 1 ) COMPAD_I2 = MESH%KNOLG%I(COMPAD_I)
                 WRITE(*,'(I6,4x,2X,4(E22.10e3))' )  
     $                COMPAD_I2, X(COMPAD_I),Y(COMPAD_I),VAL(COMPAD_I),
     $                SENS(COMPAD_I)
              ENDDO
              PRINT *,'# GRAD NORM  :: ',
     $             SQRT(SUM(SENS**2))
              PRINT*,'# COMPAD VALUE/JACOBIAN END  ', VNAME, ' [', 
     $             RNAME, ']'
          END SUBROUTINE PRINT_SENS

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
