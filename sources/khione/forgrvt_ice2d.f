!                    *****************
                  SUBROUTINE FORGRVT_ICE2D
!                    *****************
!
     & (K,ICHKBY,ALPHA1,ALPHA2,DHXP,DHYP,UM,GRVFT,GRVFN,KNP,GRAVT)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: K,ICHKBY,KNP
      DOUBLE PRECISION, INTENT(IN) :: ALPHA1,ALPHA2,DHXP,DHYP,
     &                                UM(KNP),GRAVT
      DOUBLE PRECISION, INTENT(OUT) :: GRVFT,GRVFN

      DOUBLE PRECISION:: DHDT,DHDN

!     	CALCULATE GRAVITY FORCE
      IF (ICHKBY.EQ.0) THEN
         DHDT = DHXP
         DHDN = DHYP
      ELSE
         DHDT= DHXP*ALPHA1+DHYP*ALPHA2
         DHDN=-DHXP*ALPHA2+DHYP*ALPHA1
      ENDIF

      GRVFT=-UM(K)*GRAVT*DHDT
      GRVFN=-UM(K)*GRAVT*DHDN

      RETURN
      END SUBROUTINE FORGRVT_ICE2D