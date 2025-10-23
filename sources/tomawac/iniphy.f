!> @brief COMPUTES THE WAVE PARAMETERS THAT ARE TIME-INDEPENDENT
!!        (WAVE NUMBER, GROUP VELOCITY,...).
!!
!! @note ALL THE DIRECTIONS ARE IN RADIAN AND IN THE RANGE [0 ; 2PI].
!!
!! @param[in,out] XK     DISCRETIZED WAVE NUMBER
!! @param[in,out] CG     DISCRETIZED GROUP VELOCITY
!! @param[in,out] B      JACOBIAN TO TRANSFORM N(KX,KY) INTO F(FR,TETA)
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in,out] NF     NUMBER OF FREQUENCIES
      SUBROUTINE INIPHY
     &( XK    , CG    , B     , NPOIN2, NF   )
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,GRAVIT,R2, DEPTH, FREQ,
     &                                 COSF, PROINF, SPHE, LIMSINH
!
      USE INTERFACE_TOMAWAC, EX_INIPHY => INIPHY
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)             :: NF    , NPOIN2
      DOUBLE PRECISION, INTENT(INOUT) :: B(NPOIN2,NF)  , XK(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: CG(NPOIN2,NF)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER          IP    , JF
      DOUBLE PRECISION DEUPI2,DPDSUG,AUX2,AUX1,AUX3,DEUKD
!
      DEUPI2=DEUPI**2
      DPDSUG=DEUPI2/GRAVIT
!
      IF (PROINF) THEN
!                               +----------------------+
!.............................. ! INFINITE WATER DEPTH !
!                               +----------------------+
        DO JF=1,NF
          AUX1=DPDSUG*(FREQ(JF))**2
          AUX3=0.5D0*GRAVIT/(DEUPI*FREQ(JF))
          DO IP=1,NPOIN2
            XK(IP,JF)=AUX1
            CG(IP,JF)=AUX3
          ENDDO ! IP
        ENDDO ! JF
      ELSE
!                               +--------------------+
!.............................. ! FINITE WATER DEPTH !
!                               +--------------------+
        DO JF=1,NF
          AUX2=DEUPI*FREQ(JF)
          DO IP=1,NPOIN2
            CALL WNSCOU(AUX1,FREQ(JF),DEPTH(IP))
            DEUKD=2.D0*AUX1*DEPTH(IP)
            IF(DEUKD.GT.LIMSINH) THEN
              AUX3=0.5D0*AUX2/AUX1
            ELSE
              AUX3=0.5D0*(1.D0+DEUKD/SINH(DEUKD))*AUX2/AUX1
            ENDIF
            XK(IP,JF)=AUX1
            CG(IP,JF)=AUX3
          ENDDO ! IP
        ENDDO ! JF
      ENDIF
!
!
!.....COMPUTES B TO GO FROM (KX, KY) TO (FR, TETA)
!     ===================================================
      IF (.NOT.SPHE) THEN
!                               +-----------------------------+
!.............................. ! CARTESIAN COORDINATE SYSTEM !
!                               +-----------------------------+
        DO JF=1,NF
          AUX1=DEUPI2*FREQ(JF)
          DO IP=1,NPOIN2
            B(IP,JF)= CG(IP,JF)/(AUX1*XK(IP,JF))
          ENDDO ! IP
        ENDDO ! JF
!
      ELSE
!                               +-----------------------------+
!.............................. ! SPHERICAL COORDINATE SYSTEM !
!                               +-----------------------------+
        DO JF=1,NF
          AUX1=DEUPI2*FREQ(JF)*R2
          DO IP=1,NPOIN2
            B(IP,JF)= CG(IP,JF)/(AUX1*XK(IP,JF)*COSF(IP))
          ENDDO ! IP
        ENDDO ! JF
      ENDIF
!
      RETURN
      END
