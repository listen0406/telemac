!                    *****************
                  SUBROUTINE UPDATESMOOTHLENGTH_ICE2D
!                    *****************
!
     &(KNP,HPX,HPY,PM,UM,THI0P,THIP,ANP,AREAP)

      USE DECLARATIONS_KHIONE,ONLY: HPI0,RHOICE,ANMAX
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP
      DOUBLE PRECISION, INTENT(IN) :: PM(KNP)
      DOUBLE PRECISION, INTENT(INOUT) :: HPX(KNP),HPY(KNP),UM(KNP),
     &                                   THIP(KNP),ANP(KNP),AREAP(KNP),
     &                                   THI0P(KNP)
      DOUBLE PRECISION:: ANEX,HPMAX,HPMIN
      INTEGER K

      DO K = 1, KNP
        AREAP(K) = PM(K)/UM(K)
      ENDDO

      HPMAX = 2.0*HPI0
      HPMIN = AMIN1(HPI0/100.0,1.0)
      DO K=1, KNP
          HPX(K) = SQRT(AREAP(K))
          HPX(K)=AMAX1(HPX(K),HPMIN)
         IF(HPX(K).GT.HPMAX) THEN
            UM(K) = PM(K)/(HPMAX*HPMAX)
            ANP(K) = UM(K)/(RHOICE*THI0P(K))
            ANEX = AMAX1(ANP(K)-ANMAX,0.0)
            THIP(K) = ANP(K)*THI0P(K)/(ANP(K)-ANEX)
            ANP(K) = ANP(K)-ANEX
         ENDIF
          HPX(K)=AMIN1(HPX(K),HPMAX)
          HPY(K)=HPX(K)
      ENDDO

      RETURN
      END SUBROUTINE UPDATESMOOTHLENGTH_ICE2D
