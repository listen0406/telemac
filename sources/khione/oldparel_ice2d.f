!                    *****************
                  SUBROUTINE OLDPAREL_ICE2D
!                    *****************
!
     &(XT,YT,NELM,AIRE,NELEM)

      USE DECLARATIONS_KHIONE,ONLY: A1,A2,A3,B1,B2,B3,C1,C2,C3,NODE1,
     &                              NODE2,NODE3,LINKED
      IMPLICIT NONE

      INTEGER, INTENT(IN) :: NELEM
      DOUBLE PRECISION, INTENT(IN) :: XT,YT
      DOUBLE PRECISION, INTENT(OUT) :: AIRE(NELEM)
      INTEGER, INTENT(INOUT) :: NELM
      DOUBLE PRECISION:: PHI1,PHI2,PHI3
      INTEGER I,IE,NIE,ICHK,NRDT(3),N1,KK,NRND

!     CHECK IF THE PARCEL IS STILL IN THE PREVIOUS ELEMENT
      NIE = NELM
      CALL WEIGHT_ICE2D(NIE,XT,YT,AIRE,NELEM,A1,A2,A3,B1,B2,B3,C1,C2,C3,
     &  PHI1,PHI2,PHI3,ICHK)
      IF(ICHK.EQ.1) RETURN

!    	SEARCH ALL NEIGHBOUR ELEMENTS
      NRDT(1)=NODE1(NIE)
      NRDT(2)=NODE2(NIE)
      NRDT(3)=NODE3(NIE)
      N1 = 3
      DO 50 KK=1,N1
         NRND=NRDT(KK)
         DO 10 I=1,10
            IE=LINKED(I,NRND)
            IF(IE.EQ.0) GOTO 50
            CALL WEIGHT_ICE2D
     &    (IE,XT,YT,AIRE,NELEM,A1,A2,A3,B1,B2,B3,C1,C2,C3,PHI1,PHI2,PHI3
     &    ,ICHK)
            IF (ICHK.EQ.1) THEN
               NELM=IE
               RETURN
            ENDIF
   10    CONTINUE
   50 CONTINUE

      NELM=0

      RETURN
      END SUBROUTINE OLDPAREL_ICE2D
