#ifdef COMPAD    ! do that only for active compilation

      SUBROUTINE AD_SISYPHE_MAIN_INIT
          USE DECLARATIONS_SISYPHE
          IMPLICIT NONE 
          PRINT *,'You called BOSSE AD_SISYPHE_MAIN_INIT.'
          CALL DCO_A1S_TAPE_CREATE(  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
      END SUBROUTINE AD_SISYPHE_MAIN_INIT


      SUBROUTINE AD_SISYPHE_INITIALISATION_END
          USE DECLARATIONS_SISYPHE
          USE BIEF
!          USE DECLARATIONS_TELEMAC
          USE INTERFACE_SISYPHE, ONLY: SISYPHE
          IMPLICIT NONE
          PRINT *,'You called BOSSE AD_SISYPHE_INITIALIZE_END.'
          PRINT *,'  Start tape creation ... '
          CALL DCO_A1S_TAPE_SWITCH_TO_ACTIVE
          CALL DCO_A1S_TAPE_REGISTER_VARIABLE( CHESTR%R  )
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
      END SUBROUTINE AD_SISYPHE_INITIALISATION_END


!      include '../../sisyphe_halo_checker.f90'


      SUBROUTINE AD_SISYPHE_END
          USE IEEE_ARITHMETIC
          USE DECLARATIONS_SISYPHE
!          USE SISYPHE_HALO_CHECKER
          IMPLICIT NONE
          DOUBLE PRECISION         :: mmin, mmax
          INTEGER                  :: COMPAD_I, COMPAD_I2
          INTEGER                  :: GN2S ! Global Node id to Seed

          PRINT *,'You called BOSSE AD_SISYPHE_MAIN_FINALIZE .'

          CALL DCO_A1S_TAPE_REGISTER_OUTPUT_VARIABLE( ZF%R  )
          CALL DCO_A1S_TAPE_SWITCH_TO_PASSIVE
          CALL DCO_A1S_TAPE_PRINT_STATISTICS
          CALL DCO_A1S_TAPE_ZERO_ADJOINTS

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

          CALL DCO_A1S_SET(ZF%R,1.D0, -1 )

          CALL DCO_A1S_TAPE_INTERPRET_ADJOINT

          CALL DCO_A1S_GET( CHESTR%R, PRIVE%ADR(1)%P%R, -1 )

 !!         CALL DCO_A1S_TAPE_PRINTER

          mmin = MINVAL(DCO_A1S_GET_VALUE(PRIVE%ADR(1)%P%R))
          mmax = MAXVAL(DCO_A1S_GET_VALUE(PRIVE%ADR(1)%P%R))
          print *,' DRV INFNANTEST ',
     $         .NOT. ALL(IEEE_IS_FINITE(PRIVE%ADR(1)%P%R)),
     $         DCO_A1S_GET_VALUE(mmin),  DCO_A1S_GET_VALUE(mmax)
 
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

c$$$      SUBROUTINE AD_SISYPHE_LOOPRECORDS_END
c$$$          USE IEEE_ARITHMETIC
c$$$          USE DECLARATIONS_SISYPHE
c$$$          IMPLICIT NONE
c$$$          PRINT *,'You called BOSSE  AD_SISYPHE_LOOPRECORDS_END .'
c$$$      END SUBROUTINE AD_SISYPHE_LOOPRECORDS_END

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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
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
