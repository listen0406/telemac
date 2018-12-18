!                    *****************
                  SUBROUTINE HEAP_ICE2D
!                    *****************
!
     &(XP,NN,NSORT)

      IMPLICIT NONE

      INTEGER, INTENT(IN) :: NN
      DOUBLE PRECISION, INTENT(IN) :: XP(NN)
      INTEGER, INTENT(INOUT) :: NSORT(NN)
      DOUBLE PRECISION:: X
      INTEGER I,J,L,K,M,NX,NS

!     SORT PARCELS BASED ON XP COORDINATE BY MEANS OF HEAP METHOD
      L=NN
      K=L/2
      DO 30 M=K,1,-1
         I=M
         J=I+I
         X=XP(NSORT(I))
         NX=NSORT(I)
  10     IF (J.LE.L) THEN
            IF (J.LT.L) THEN
               IF(XP(NSORT(J)).LT.XP(NSORT(J+1))) J=J+1
            ENDIF
            IF (X.LT.XP(NSORT(J))) THEN
               NSORT(I)=NSORT(J)
               I=J
               J=I+I
            ELSE
               GOTO 20
            ENDIF
            GOTO 10
         ENDIF
  20     NSORT(I)=NX
  30  CONTINUE
      DO 100 NS=L,2,-1
         X=XP(NSORT(1))
         NX=NSORT(1)
         NSORT(1)=NSORT(NS)
         NSORT(NS)=NX
         I=1
         J=2
         X=XP(NSORT(1))
         NX=NSORT(1)
         K=NS-1
  50     IF (J.LE.K) THEN
            IF (J.LT.K) THEN
               IF(XP(NSORT(J)).LT.XP(NSORT(J+1))) J=J+1
            ENDIF
            IF (X.LT.XP(NSORT(J))) THEN
               NSORT(I)=NSORT(J)
               I=J
               J=I+I
            ELSE
               GOTO 60
            END IF
            GOTO 50
         ENDIF
  60     NSORT(I)=NX
 100  CONTINUE

      RETURN
      END SUBROUTINE HEAP_ICE2D