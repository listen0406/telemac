!> @brief COMPUTE TANGENT VELOCITIES VALUES ON A NODE OF A WEIR (TYPE 2)
!!
!! @param[in]     IP     INDEX OF THE NODE
!! @param[in]     NKFROT FRICTION LAW, PER POINT
!! @param[in]     CHESTR FRICTION COEFFICIENT
!! @param[in]     H      WATER DEPTH ON THE WEIR
!! @param[in]     PENTE  LATERAL SLOPE OF WATER ON THE WEIR
!! @param[in]     KARMAN VON KARMAN CONSTANT
!! @param[out]    UTAN   TANGENTIAL VELOCITY
      SUBROUTINE CALCUL_TANG_W2
     &(IP,NKFROT,CHESTR,H,PENTE,KARMAN,UTAN)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER, INTENT(IN)           :: IP
      INTEGER, INTENT(IN)           :: NKFROT(*)
      DOUBLE PRECISION, INTENT(IN)  :: H,PENTE,KARMAN
      DOUBLE PRECISION, INTENT(IN)  :: CHESTR(*)
      DOUBLE PRECISION, INTENT(OUT) :: UTAN
!
      DOUBLE PRECISION CZ,HH
!
!-----------------------------------------------------------------------
!
      IF(NKFROT(IP).EQ.2) THEN
        UTAN = CHESTR(IP)*SQRT(H*ABS(PENTE))*SIGN(1.D0,PENTE)
      ELSEIF(NKFROT(IP).EQ.3) THEN
        UTAN = CHESTR(IP)*H**(2.D0/3.D0)*SQRT(ABS(PENTE))
     &          *SIGN(1.D0,PENTE)
      ELSEIF(NKFROT(IP).EQ.4) THEN
        UTAN = H**(2.D0/3.D0)*SQRT(ABS(PENTE))
     &          *SIGN(1.D0,PENTE)/CHESTR(IP)
      ELSEIF(NKFROT(IP).EQ.5) THEN
        HH    = MAX(H,1.D-9)
        CZ    = MAX(1.D-9,LOG(11.D0*HH/MAX(CHESTR(IP),1.D-9))
     &          /KARMAN)
        UTAN = CZ*SQRT(HH*ABS(PENTE))*SIGN(1.D0,PENTE)
      ELSE
        WRITE(LU,*)'CALCUL_TANG_W2 : UNKNOWN OPTION:',NKFROT(IP)
        WRITE(LU,*)'                 FOR THE FRICTION LAW'
        CALL PLANTE(1)
        STOP
      ENDIF
!
      RETURN
      END
