!     ********************************************
      SUBROUTINE BEDLOAD_AVALANCHE
     &       (QSC,QSS,RATIO_SAND,XMVS,DZFDX,DZFDY)
!     ********************************************
!      
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Computes the avalanching effect after APSLEY AND STANSBY JHR 2008
!
!>@param[in,out] QSC         Bed load transport rate [m2/s]->[kg*(m-1*s-1)]
!>@param[in,out] QSS         Suspended load transport rate
!>@param[in]     RATIO_SAND  Mass fraction of sand
!>@param[in]     XMVS        Sediment density (kg/m3)
!>@param[in,out] DZFDX       Bottom slope in the x-direction
!>@param[in,out] DZFDY       Bottom slope in the y-direction      
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY : DT,PHISED,NPOIN,MESH,MSK,MASKEL,
     & IELMT,ZF,UNSV2D,PI,VOLU2D,S,XKV0      
      USE DECLARATIONS_SPECIAL
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IMPLICIT NONE
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: QSC,QSS
      DOUBLE PRECISION, INTENT (IN)   :: RATIO_SAND(NPOIN),XMVS
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: DZFDX, DZFDY ! -- T1,T2     
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION :: AVAL, AVAL2
      DOUBLE PRECISION :: TANBETA,COSBETA,LCELL,POROS,TANPHI      

!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!

!     COMPUTES THE SLOPE  : D(ZF)/DX ET D(ZF)/DY (AT THE NODES)
!
      CALL VECTOR(DZFDX, '=', 'GRADF          X',IELMT,1.D0,ZF,S,S,
     &            S,S,S,MESH,MSK,MASKEL)
      CALL VECTOR(DZFDY, '=', 'GRADF          Y',IELMT,1.D0,ZF,S,S,
     &            S,S,S,MESH,MSK,MASKEL)
!
      IF(NCSIZE.GT.1) THEN
        CALL PARCOM(DZFDX,2,MESH)
        CALL PARCOM(DZFDY,2,MESH)
      ENDIF
!
      CALL OS('X=XY    ',X=DZFDX,Y=UNSV2D)
      CALL OS('X=XY    ',X=DZFDY,Y=UNSV2D)

      
!      BEGINNING AVALANCHING 
! Q_AVALANCHE = (1-P) (0.5*L**2*(TAN(BETA)-TAN(PHISED))) / (COS(BETA) * DT)
! P : POROSITY
! L : MAX. HOR. DIMENSION OF THE CELL 
! BETA : SLOPE ANGLE
! PHISED : ANGLE OF REPOSE
! DT : TIME STEP
! TANPHI =TAN(PHISED*PI/180.D0)

! 
      TANPHI = TAN(PHISED*PI/180.D0)
! POROSITY IS TAKEN FROM THE ACTIVE LAYER
      DO I=1,NPOIN
! LENGTH IS ASSUMED THE SQUARE ROOT OF THE ELEMENT AREA 
        LCELL = SQRT(VOLU2D%R(I))
!
!     TANBETA = SQRT(DZFDX%R(I)**2.D0+DZFDY%R(I)**2.D0)/COSBETA
        TANBETA = SQRT(DZFDX%R(I)*DZFDX%R(I)+DZFDY%R(I)*DZFDY%R(I))
        COSBETA = 1.D0/SQRT(1.D0+DZFDX%R(I)*DZFDX%R(I)+
     &       DZFDY%R(I)*DZFDY%R(I))

        IF(TANBETA.GT.TANPHI) THEN            

          AVAL = (1-XKV0(1))*0.5D0*LCELL*LCELL
     &     *(TANBETA-TANPHI)/DT /COSBETA        
        ELSE
         AVAL = 0.D0
        ENDIF
        AVAL2 = AVAL*RATIO_SAND(I)

        QSC%R(I) = QSC%R(I) + AVAL2 * XMVS
        QSS%R(I) = QSS%R(I) + AVAL2 * XMVS
      ENDDO

      RETURN
      END SUBROUTINE
