!                   *****************
                    SUBROUTINE VITFON
!                   *****************
!
     &(VIFOND, F, XK , NF    , NPOIN2, NDIRE )
!
!***********************************************************************
! TOMAWAC   V6P1                                   29/06/2011
!***********************************************************************
!
!brief    COMPUTES THE MAXIMUM ORBITAL VELOCITY NEAR THE BOTTOM
!+               (AVERAGE VELOCITY ON THE SPECTRUM).
!
!history  M. BENOIT
!+        05/07/96
!+        V1P2
!+
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DEPTH          |-->| WATER DEPTH
!| DFREQ          |-->| FREQUENCY STEPS BETWEEN DISCRETIZED FREQUENCIES
!| F              |-->| VARIANCE DENSITY DIRECTIONAL SPECTRUM
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| UWBM           |<--| MAXIMUM ORBITAL VELOCITY NEAR THE BOTTOM
!| XK             |-->| DISCRETIZED WAVE NUMBER
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,GRAVIT, DFREQ, DEPTH,
     &                                 LIMSINH
!
      USE INTERFACE_TOMAWAC, EX_VITFON => VITFON
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NF,NDIRE,NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: XK(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: VIFOND(NPOIN2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IP    , JP    , JF
      DOUBLE PRECISION DTETAR, DEUKD , COEF , BETAA
!
!-----------------------------------------------------------------------
!
      DTETAR=DEUPI/FLOAT(NDIRE)
!
      DO IP = 1,NPOIN2
        VIFOND(IP) = 0.D0
!
!     SUMS UP THE DISCRETISED PART OF THE SPECTRUM
!
        DO JF = 1,NF
          COEF=2.D0*GRAVIT*DFREQ(JF)*DTETAR
          DEUKD = 2.D0*DEPTH(IP)*XK(IP,JF)
          IF(DEUKD.GT.LIMSINH) THEN
            BETAA = 0.D0
          ELSE   
            BETAA = COEF*XK(IP,JF)/SINH(DEUKD)
          ENDIF   
          DO JP = 1,NDIRE
            VIFOND(IP) = VIFOND(IP) + F(IP,JP,JF)*BETAA
          ENDDO
        ENDDO
!
        IF (VIFOND(IP).GE.0) THEN
          VIFOND(IP) = SQRT(VIFOND(IP))
        ELSE
          WRITE(*,*) 'VITESSE NEGATIVE'
          CALL PLANTE(0)
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
