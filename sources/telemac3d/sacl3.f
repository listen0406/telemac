
!> @brief COMPUTES KBOR, EBOR AND AUBOR WHEN THE TURBULENCE
!!        MODEL IS SPALART OR DES.
!!
!! @param[in,out] NUBORF
!! @param[in,out] LINUBOF
!! @param[in,out] NUBORL
!! @param[in,out] LINUBOL
!! @param[in,out] LIUBOL  TYPE OF BOUNDARY CONDITIONS ON U ON THE LATERAL WALLS
!! @param[in]     H       WATER DEPTH AT TIME N
!! @param[in]     Z       ELEVATION OF REAL 3D MESH POINTS
!! @param[in]     NBOR    GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     NPOIN2  NUMBER OF POINTS IN 2D
!! @param[in,out] NPLAN   NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     NPTFR   NUMBER OF BOUNDARY POINTS IN 2D
!! @param[in]     KARMAN  KARMAN CONSTANT
!! @param[in]     UETCAR  USTAR**2
!! @param[in]     NUMIN
!! @param[in]     KENT    CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VALUE
!! @param[in]     KENTU   CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VELOCITY
!! @param[in]     KSORT   CONVENTION FOR FREE OUTPUT
!! @param[in]     KADH    CONVENTION FOR NO SLIP BOUNDARY CONDITION
!! @param[in]     KLOG    CONVENTION FOR LOGARITHMIC WALL
!! @param[in]     FICTIF
      SUBROUTINE SACL3
     &(NUBORF,LINUBOF,
     & NUBORL,LINUBOL,LIUBOL,
     & H,Z,NBOR,NPOIN2,NPLAN,NPTFR,
     & KARMAN,UETCAR,
     & NUMIN,KENT,KENTU,KSORT,KADH,KLOG,FICTIF)
!
      USE INTERFACE_TELEMAC3D, EX_SACL3 => SACL3
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC3D, ONLY: IPBOT
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPTFR, NPLAN, NPOIN2,KENTU
      INTEGER, INTENT(IN) :: KENT,KSORT,KADH,KLOG
!
      INTEGER, INTENT(INOUT) :: LINUBOF(NPOIN2)
      INTEGER, INTENT(INOUT) :: LINUBOL(NPTFR,NPLAN)
      INTEGER, INTENT(INOUT) :: LIUBOL(NPTFR,NPLAN)
!
      INTEGER, INTENT(IN) :: NBOR(NPTFR)
!
      DOUBLE PRECISION, INTENT(IN) :: Z(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN) :: H(NPOIN2) ,UETCAR(NPOIN2)
!
      DOUBLE PRECISION, INTENT(INOUT) :: NUBORF(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: NUBORL(NPTFR,NPLAN)

!
      DOUBLE PRECISION, INTENT(IN) :: NUMIN, KARMAN, FICTIF

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!-----------------------------------------------------------------------
!
      INTEGER IPTFR,IPLAN,IPOIN2,IP,IBOT
!
      DOUBLE PRECISION HAUT,DISTFOND
!     DOUBLE PRECISION DIST
!

!
      INTRINSIC SQRT,MAX
!
!-----------------------------------------------------------------------
!

!=======================================================================
!     BOTTOM
!=======================================================================
!
!
      DO IPOIN2=1,NPOIN2
!
        IF(IPBOT%I(IPOIN2).EQ.0) THEN
!         NORMAL CASE
          !DIST =(Z(IPOIN2,2)-Z(IPOIN2,1))/FICTIF
          IF(LINUBOF(IPOIN2).EQ.KENT) THEN
            NUBORF(IPOIN2)=NUMIN!MAX(KARMAN*DIST*SQRT(UETCAR(IPOIN2)),NUMIN)
          ENDIF
        ELSE
!         RISK OF SMASHED PLANES OR TIDAL FLATS
          IPLAN=IPBOT%I(IPOIN2)+1
          IF(IPLAN.EQ.NPLAN) THEN
!           CASE OF TIDAL FLATS
            IF(LINUBOF(IPOIN2).EQ.KENT) THEN
              NUBORF(IPOIN2)=NUMIN
            ENDIF
!           IN THIS CASE KBORF COMPUTED ABOVE MAY YIELD
!           ABNORMAL VALUES OF VISCOSITY
          ELSE
            !DIST =(Z(IPOIN2,IPLAN+1)-Z(IPOIN2,IPLAN))/FICTIF
!           CASE OF SMASHED PLANES : DIST COMPUTED ON FIRST FREE LAYER
            IF(LINUBOF(IPOIN2).EQ.KENT) THEN
              NUBORF(IPOIN2)=NUMIN!MAX(KARMAN*DIST*SQRT(UETCAR(IPOIN2)),NUMIN)
            ENDIF
          ENDIF
        ENDIF
!
      ENDDO
!
!=======================================================================
!     FREE SURFACE
!=======================================================================

!=======================================================================
!     LATERAL BOUNDARIES
!=======================================================================
!
      DO IPTFR=1,NPTFR
!
        IPOIN2 = NBOR(IPTFR)
        HAUT   = MAX(H(IPOIN2),1.D-7)

!
        DO IPLAN=1,NPLAN
!
          IP=MAX(IPLAN,2)
          IBOT=MIN(IPBOT%I(IPOIN2)+1,NPLAN-1)
!         DISTANCE TO BOTTOM (WILL BE 0 WITH TIDAL FLATS)
          DISTFOND = (Z(IPOIN2,IP)-Z(IPOIN2,IBOT))
          IF(LINUBOL(IPTFR,IPLAN).EQ.KENT) THEN

            IF(LIUBOL(IPTFR,IPLAN).EQ.KENT.OR.
     &         LIUBOL(IPTFR,IPLAN).EQ.KENTU.OR.
     &         LIUBOL(IPTFR,IPLAN).EQ.KSORT     ) THEN

              NUBORL(IPTFR,IPLAN)=MAX(KARMAN*(1.D0-DISTFOND/HAUT)**2*
     &                            SQRT(UETCAR(IPOIN2))*DISTFOND,NUMIN)

            ELSEIF(LIUBOL(IPTFR,IPLAN).EQ.KLOG .OR.
     &             LIUBOL(IPTFR,IPLAN).EQ.KADH) THEN
              NUBORL(IPTFR,IPLAN)=NUMIN
!
            ELSE
              WRITE(LU,112) IPTFR,LIUBOL(IPTFR,IPLAN)
              CALL PLANTE(1)
              STOP
!
!           *****
            ENDIF
!           *****
!
          ENDIF
!         -----

        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
112   FORMAT(' SACL3 : BOUNDARY NODE',I6,
     &       ' - UNEXPECTED CONDITION FOR KBOR : LIUBOR =',I6)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
