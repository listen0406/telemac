!                    *****************
                  SUBROUTINE PARCELSTATISTIC_ICE2D
!                    *****************
!
     & (NELEM,NPOIN,KNP,NPARELM,NPARSINEL,NPARSONOD,NODE1,NODE2,NODE3)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NELEM,NPOIN,KNP,NODE1(NELEM),NODE2(NELEM),
     &                       NODE3(NELEM),NPARELM(KNP)
      INTEGER, INTENT(OUT) :: NPARSINEL(NELEM),NPARSONOD(NPOIN)
      INTEGER K,NIE,K1,K2,K3

!     PARCEL NUMBER IN EACH ELEMENT

      DO 10 K = 1, NELEM
          NPARSINEL(K) = 0
  10  CONTINUE

      DO 20 K = 1, NPOIN
          NPARSONOD(K) = 0
  20	 CONTINUE

      DO 30 K = 1, KNP
          NIE = NPARELM(K)
          IF (NIE.GE.1.AND.NIE.LE.NELEM) THEN
             NPARSINEL(NIE) = NPARSINEL(NIE) + 1
             K1 = NODE1(NIE)
             K2 = NODE2(NIE)
             K3 = NODE3(NIE)
             NPARSONOD(K1) = NPARSONOD(K1) + 1
             NPARSONOD(K2) = NPARSONOD(K2) + 1
             NPARSONOD(K3) = NPARSONOD(K3) + 1
          END IF
  30	 CONTINUE

!      MAXPARINELE = 0
!      DO 40 I = 1, NEL
!         IF (NPARSINEL(I).GT.MAXPARINELE) THEN
!             MAXPARINELE = NPARSINEL(I)
!             NELENO = I
!          END IF
!  40 	CONTINUE

      RETURN
      END SUBROUTINE PARCELSTATISTIC_ICE2D