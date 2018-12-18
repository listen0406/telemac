!                    *****************
                  SUBROUTINE PARSINEL_ICE2D
!                    *****************
!
     &(XP,YP,KNP,NPARELM,AIRE,NELEM)

      USE BIEF
!      USE DECLARATIONS_TELEMAC2D,ONLY :MESH

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP,NELEM
      INTEGER, INTENT(INOUT) :: NPARELM(KNP)
      DOUBLE PRECISION, INTENT(IN) :: XP(KNP),YP(KNP),AIRE(NELEM)

      DOUBLE PRECISION:: XT,YT
      INTEGER NELM,K

      DO 100 K = 1, KNP
         IF(XP(K).EQ.-100000.0) GO TO 100
         XT=XP(K)
         YT=YP(K)
         NELM = NPARELM(K)
         IF ( NELM.GT.0) THEN
            CALL OLDPAREL_ICE2D(XT,YT,NELM,AIRE,NELEM)
	         IF (NELM.GT.0) THEN
               NPARELM(K) = NELM
	         ELSE
               NPARELM(K) = 0
	         ENDIF
	        ENDIF

	      IF ( NELM.EQ.0) THEN
	        CALL NEWPAREL_ICE2D(XT,YT,NELM,AIRE,NELEM)
	        IF (NELM.GT.0) THEN
               NPARELM(K) = NELM
	        ELSE
               NPARELM(K) = 0
	        ENDIF
       ENDIF
  100 CONTINUE

      RETURN
      END SUBROUTINE PARSINEL_ICE2D