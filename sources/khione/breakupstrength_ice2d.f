!                    *****************
                 SUBROUTINE BREAKUPSTRENGTH_ICE2D
!                    *****************
!
     &(KNP,SIGXX,SIGYY,SIGXY,THIP,ANP,STRENGTH,IDELTA)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP
      DOUBLE PRECISION, INTENT(IN) :: SIGXX(KNP),SIGYY(KNP),SIGXY(KNP),
     &                                THIP(KNP),ANP(KNP),STRENGTH
      INTEGER,INTENT(INOUT) :: IDELTA(KNP)
      DOUBLE PRECISION :: SIG1,FORCE
      INTEGER K

       DO K = 1, KNP
          IF ( IDELTA(K).EQ.2 ) THEN
             SIG1=0.5*(SIGXX(K)+SIGYY(K)-
     &         SQRT((SIGXX(K)-SIGYY(K))**2+4.*SIGXY(K)**2))
             FORCE=ABS(SIG1)*THIP(K)*ANP(K)
             IF ( FORCE.GT.STRENGTH ) THEN
                IDELTA(K)=0
             END IF
          END IF
       ENDDO

      RETURN
      END SUBROUTINE BREAKUPSTRENGTH_ICE2D