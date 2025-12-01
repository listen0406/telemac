!> @brief COMPUTES THE REAERATION AT WEIRS
!!
!! @warning This is not a source term, this routine changes directly TN
!!          Questions:
!!          1- it changes TN at time tn while it has to be done in tn+1
!!          2- it affects the mass conservation !! to adapt bilant
!!
!! @param[in]     FORMRS  WHICH FROMULA TO COMPUTE RS
!! @param[in]     H1      WATER DEPTH UPSRTEAM WEIR
!! @param[in]     H2      WATER DEPTH DOWNSTREAM WEIR
!! @param[in]     ABRS    COEFFICIENT A AND B USED IN RS FORMUL
!! @param[in]     WATTEMP TEMPERATURE OF WATER
!! @param[in]     EPS     TO AVOID DIVISION BY 0
!! @param[in]     O2SATU  O2 SATURATION DENSITY OF WATER (CS)
!! @param[in]     TRUP    TRACER VALUE UPSTREAM WEIR
!! @param[in,out] TN      TRACER AT TIME tn
!! @param[in]     IND_O2
!! @param[in]     IR      NODE NUMBER (BELONGS TO WEIR DOWNSTREAM)
      SUBROUTINE REAER_WEIR
     &(FORMRS,H1,H2,ABRS,WATTEMP,EPS,O2SATU,TRUP,TN,IND_O2,IR)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL
      USE INTERFACE_WAQTEL, EX_REAER_WEIR => REAER_WEIR
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)     :: FORMRS,IR
      DOUBLE PRECISION, INTENT(IN)     :: EPS,H1,H2,ABRS(2),WATTEMP
      DOUBLE PRECISION, INTENT(IN)     :: TRUP,O2SATU
      INTEGER,          INTENT(IN)     :: IND_O2
      TYPE(BIEF_OBJ)   , INTENT(INOUT) :: TN
      INTRINSIC ABS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES
      DOUBLE PRECISION  DZ,RSW,TRDO,AB
!
!
      DZ= ABS(H2-H1)
      RSW = 0.D0
!     LETS'S COMPUTE RS IF IT IS NOT TAKEN CONSTANT
      IF(FORMRS.NE.0) THEN
        AB=ABRS(1)*ABRS(2)
!       GAMESON FORMULA 1
        IF(FORMRS.EQ.1)     THEN
          RSW=1.D0+0.5D0*AB*DZ
!       GAMESON FORMULA2
        ELSEIF(FORMRS.EQ.2) THEN
!         BUG BEFORE V8P0, NOT RSW = 0.11*AB*...
          RSW = 1.D0+0.36D0*AB*(1.D0+0.046D0*WATTEMP)*DZ
!       WRL FORMULA 1 (NO NEED TO AB ? )
        ELSEIF(FORMRS.EQ.3 )THEN
          RSW = 1.D0+0.69D0*DZ*(1.D0-0.11D0*DZ )
     &       *( 1.D0+0.046D0*WATTEMP)
!       WRL FORMULA 2
        ELSEIF (FORMRS.EQ.4)THEN
          RSW = 1.D0+0.38D0*AB*DZ*(1.D0-0.11D0*DZ)
     &       * (1.D0+0.046D0*WATTEMP )
        ELSE
          WRITE(LU,*)'FORMULA FOR RS (WEIR REAERATION) '
          WRITE(LU,*)' NOT VALID  :',FORMRS
          WRITE(LU,*)'POSSIBLE CHOICES ARE FROM 1 TO 4'
          CALL PLANTE(1)
          STOP
        ENDIF
!
!       FORCING O2 DENSITY DOWNSTREAM THE WEIR
!
        IF(ABS(RSW).GT.EPS)THEN
          TRDO = O2SATU + (TRUP-O2SATU)/RSW
        ELSE
          WRITE(LU,*)'REAER_WEIR:RSW VERY SMALL',RSW
          CALL PLANTE(1)
          STOP
        ENDIF
        IF(NCSIZE.GT.1)TRDO = P_MIN(TRDO)+P_MAX(TRDO)
!       O2 PROCESS
        TN%ADR(IND_O2)%P%R(IR)=TRDO
      ENDIF
!
      RETURN
      END
!
!-----------------------------------------------------------------------
!
