!> @brief COMPUTES KBOR, EBOR WHEN THE TURBULENCE
!!        MODEL IS K-EPSILON.
!!
!! @param[in,out] KBOR   TURBULENTE KINETIC ENERGY ON BOUNDARIES
!! @param[in,out] EBOR   TURBULENT ENERGY DISSIPATION AT BOUNDARY
!! @param[in]     CF     ADIMENSIONAL FRICTION COEFFICIENT
!! @param[in]     DISBOR DISTANCE TO BOUNDARY
!! @param[in]     UN     X-COMPONENT OF VELOCITY AT TIME T(N)
!! @param[in]     VN     Y-COMPONENT OF VELOCITY AT TIME T(N)
!! @param[in]     HN     WATER DEPTH AT TIME T(N)
!! @param[in]     LIMKEP BOUNDARY CONDITIONS ON K AND EPSILON
!! @param[in]     LIUBOR TYPE OF BOUNDARY CONDITIONS ON VELOCITY
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     KARMAN VON KARMAN CONSTANT
!! @param[in]     CMU    CONSTANT OF K-EPSILON MODEL
!! @param[in]     C2     CONSTANT OF K-EPSILON MODEL
!! @param[in]     ESTAR  CONSTANT OF K-EPSILON MODEL
!! @param[in]     SCHMIT CONSTANT OF K-EPSILON MODEL
!! @param[in]     EMIN   MINIMUM TURBULENT ENERGY DISSIPATION
!! @param[in]     KDIR   CONVENTION FOR DIRICHLET POINT
!! @param[in]     KENT   CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VALUE
!! @param[in]     KENTU  CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VELOCITY
!! @param[in]     KADH   CONVENTION FOR NO SLIP BOUNDARY CONDITION
!! @param[in]     KLOG   CONVENTION FOR SOLID BOUNDARY
!! @param[in]     UETUTA FRICTION VELOCITY/TANGENTIAL VELOCITY
      SUBROUTINE KEPSCL
     &(KBOR,EBOR,CF,DISBOR,
     & UN,VN,HN,LIMKEP,LIUBOR,NBOR,NPTFR,
     & KARMAN,CMU,C2,ESTAR,SCHMIT,EMIN,
     & KDIR,KENT,KENTU,KADH,KLOG,UETUTA)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPTFR
      INTEGER, INTENT(IN) :: KDIR,KENT,KADH,KLOG,KENTU
      INTEGER, INTENT(IN) :: NBOR(NPTFR)
      INTEGER, INTENT(IN) :: LIMKEP(NPTFR,2),LIUBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: EMIN
      DOUBLE PRECISION, INTENT(IN)    :: CF(*),UETUTA(*)
      DOUBLE PRECISION, INTENT(IN)    :: UN(*),VN(*),HN(*),DISBOR(*)
      DOUBLE PRECISION, INTENT(INOUT) :: KBOR(*),EBOR(*)
      DOUBLE PRECISION, INTENT(IN) :: KARMAN,CMU,C2,ESTAR,SCHMIT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,K
!
      DOUBLE PRECISION KFOND,EFOND,CEPS,USTAR
      DOUBLE PRECISION SSQCMU,UTANG,DIST,DENOM,EBORD,KBORD
!
!-----------------------------------------------------------------------
!
      INTRINSIC SQRT,MAX
!
!-----------------------------------------------------------------------
!
      SSQCMU = 1.D0/ SQRT(CMU)
!
!=======================================================================
!
!  LOOP ON THE BOUNDARY NODES
!
!  COMPUTES KBOR,EBOR
!
!=======================================================================
!
      DO K=1,NPTFR
!
        KBOR(K) = 0.D0
        EBOR(K) = 0.D0
        N     = NBOR(K)
        UTANG = SQRT( UN(N)**2 + VN(N)**2 )
!       BEWARE : MODIFIED FROM PRINCIPLE NOTE
!       DIST  = DISBOR(K)*0.1D0
        DIST  = DISBOR(K)*0.33D0
!
!  DIRICHLET ON K
!  ---------------
!
        IF(LIMKEP(K,1).EQ.KDIR) THEN
!       ----------------------------
!
!         ************************************************
          IF(LIUBOR(K).EQ.KENT.OR.LIUBOR(K).EQ.KENTU) THEN
!         ************************************************
!
!           INPUT BOUNDARY: TURBULENCE DUE TO THE BOTTOM
!
            CEPS    = C2*SQRT(CMU)/SQRT(ESTAR*SCHMIT) /
     &                (0.5D0*CF(N))**0.75D0
            DENOM   = CEPS * 0.5D0*CF(N)
            USTAR = SQRT( 0.5D0 * CF(N) * ( UN(N)**2 + VN(N)**2 ) )
            KBOR(K) = C2 * USTAR**2 / MAX(DENOM,1.D-10)
!
!         ***************************************************
          ELSEIF(LIUBOR(K).EQ.KLOG.OR.LIUBOR(K).EQ.KADH) THEN
!         ***************************************************
!
!           WALL
!
            CEPS    = C2*SQRT(CMU)/SQRT(ESTAR*SCHMIT) /
     &                (0.5D0*CF(N))**0.75D0
            DENOM   = CEPS * 0.5D0*CF(N)
            USTAR = SQRT( 0.5D0 * CF(N) * ( UN(N)**2 + VN(N)**2 ) )
            KFOND   = C2 * USTAR**2 / MAX(DENOM,1.D-10)
            KBORD   = SSQCMU*(UETUTA(K)*UTANG)**2
            KBOR(K) = KBORD + KFOND
!
!         ****
          ELSE
!         ****
!
            WRITE(LU,501) K,LIUBOR(K)
501         FORMAT(1X,'KEPSCL: BOUNDARY POINT ',1I6,
     &                'UNKNOWN CASE FOR KBOR',1X,'LIUBOR=',1I6)
            CALL PLANTE(1)
            STOP
!
!         *****
          ENDIF
!         *****
!
        ENDIF
!       -----
!
!  DIRICHLET ON EPSILON
!  ---------------------
!
        IF(LIMKEP(K,2).EQ.KDIR) THEN
!       ----------------------------
!
!         ************************************************
          IF(LIUBOR(K).EQ.KENT.OR.LIUBOR(K).EQ.KENTU) THEN
!         ************************************************
!
!           INPUT BOUNDARY: TURBULENCE DUE TO THE BOTTOM
!
            DENOM   = SQRT(0.5D0*CF(N)) * HN(N)
            USTAR   = SQRT(0.5D0*CF(N) * ( UN(N)**2 + VN(N)**2 ) )
            EFOND   = USTAR**3 / MAX(DENOM,1.D-10)
            EBOR(K) = MAX( EFOND , EMIN )
!
!         ***************************************************
          ELSEIF(LIUBOR(K).EQ.KLOG.OR.LIUBOR(K).EQ.KADH) THEN
!         ***************************************************
!
!           WALL
!
            DENOM   = SQRT(0.5D0*CF(N)) * HN(N)
            USTAR   = SQRT(0.5D0*CF(N) * ( UN(N)**2 + VN(N)**2 ) )
            EFOND   = USTAR**3 / MAX(DENOM,1.D-10)
            EBORD   = (UETUTA(K)*UTANG)**3 / ( KARMAN*DIST )
            EBOR(K) = MAX( EBORD + EFOND, EMIN )
!
!         ****
          ELSE
!         ****
!
!           OTHER
!
            WRITE(LU,601) K,LIUBOR(K)
601         FORMAT(1X,'KEPSCL: BOUNDARY POINT ',1I6,
     &                'UNKNOWN CASE FOR EBOR',1X,'LIUBOR=',1I6)
            CALL PLANTE(1)
            STOP
!
!         *****
          ENDIF
!         *****
!
        ENDIF
!       -----
!
      ENDDO
!
!=======================================================================
!
!                   /* END OF LOOP ON BOUNDARY NODES */
!
!=======================================================================
!
      RETURN
      END
