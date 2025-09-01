!> @brief INITIALISES THE BOUNDARY CONDITIONS FOR THE DIFFUSION STEP
!!        - SOURCE TERMS OF THE K-EPSILON MODEL.
!!
!! @warning LIMKEP IS BUILT FROM LIUBOR (LIKBOR AND LIEBOR DO NOT EXIST)
!!
!! @param[in,out] LIMKEP BOUNDARY CONDITIONS FOR K AND EPSILON
!! @param[in]     LIUBOR TYPE OF BOUNDARY CONDITIONS ON VELOCITY
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     KENT   CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VALUE
!! @param[in]     KENTU  CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VELOCITY
!! @param[in]     KSORT  CONVENTION FOR FREE OUTPUT
!! @param[in]     KADH   CONVENTION FOR NO SLIP BOUNDARY CONDITION
!! @param[in]     KLOG   CONVENTION FOR SOLID BOUNDARY
!! @param[in]     KINC   CONVENTION FOR INCIDENT WAVE BOUNDARY CONDITION
!! @param[in]     KNEU   CONVENTION FOR NEUMANN CONDITION
!! @param[in]     KDIR   CONVENTION FOR DIRICHLET POINT
      SUBROUTINE KEPSIN
     &(LIMKEP,LIUBOR,NPTFR,KENT,KENTU,KSORT,KADH,KLOG,KINC,KNEU,KDIR)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NPTFR,KENT,KSORT,KADH,KLOG
      INTEGER, INTENT(IN)    :: KINC,KNEU,KDIR,KENTU
      INTEGER, INTENT(INOUT) :: LIMKEP(NPTFR,2)
      INTEGER, INTENT(IN)    :: LIUBOR(NPTFR)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K
!
!-----------------------------------------------------------------------
!
!  BUILDS THE ARRAY LIMKEP
!
      DO K=1,NPTFR
!
        IF(LIUBOR(K).EQ.KENT) THEN
!
          LIMKEP(K,1) = KDIR
          LIMKEP(K,2) = KDIR
!
        ELSEIF(LIUBOR(K).EQ.KENTU) THEN
!
          LIMKEP(K,1) = KDIR
          LIMKEP(K,2) = KDIR
!
        ELSEIF(LIUBOR(K).EQ.KADH) THEN
!
          LIMKEP(K,1) = KDIR
          LIMKEP(K,2) = KDIR
!
        ELSEIF(LIUBOR(K).EQ.KSORT) THEN
!
          LIMKEP(K,1) = KNEU
          LIMKEP(K,2) = KNEU
!
        ELSEIF(LIUBOR(K).EQ.KINC) THEN
!
          LIMKEP(K,1) = KNEU
          LIMKEP(K,2) = KNEU
!
        ELSEIF(LIUBOR(K).EQ.KLOG ) THEN
!
          LIMKEP(K,1) = KDIR
          LIMKEP(K,2) = KDIR
!
        ELSE
!
          WRITE(LU,101) K,LIUBOR(K)
101       FORMAT(1X,'KEPSIN: K=',1I6,' LIUBOR=',1I6,' UNKNOWN CASE')
          CALL PLANTE(1)
          STOP
!
        ENDIF
!
      ENDDO ! K
!
!-----------------------------------------------------------------------
!
      RETURN
      END
