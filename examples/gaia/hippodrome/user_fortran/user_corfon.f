!                    **********************
                     SUBROUTINE USER_CORFON
!                    **********************
!
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    MODIFIES THE BOTTOM TOPOGRAPHY.
!
!warning  USER SUBROUTINE
!
!history  Y AUDOUIN (LNHE)
!+        20/09/2018
!+        V8P0
!+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER I
      DOUBLE PRECISION AMP_BOSSE,AMP_PENTE_LATERALE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      AMP_BOSSE = 3.5D0
      AMP_PENTE_LATERALE = 10.D0
!
      DO I=1,NPOIN
!***********bosse
        IF(Y(I).LE.0.D0) THEN
         IF(X(I).GE.-300.D0.AND.X(I).LE.-100.D0) THEN
           ZF%R(I)= ZF%R(I)+((X(I)-(-300.D0))/200.D0)*AMP_BOSSE
         ENDIF
         IF(X(I).GE.-100.D0.AND.X(I).LE.100.D0) THEN
           ZF%R(I)= ZF%R(I)+AMP_BOSSE
         ENDIF
         IF(X(I).GE.100.D0.AND.X(I).LE.300.D0) THEN
           ZF%R(I)= (ZF%R(I)+AMP_BOSSE)-
     &             ((X(I)-(100.D0))/200.D0)*AMP_BOSSE
         ENDIF
        ENDIF
!***********etranglement pour banc decouvrant
        IF(Y(I).GT.0.D0.AND.Y(I).LE.700.D0) THEN
            IF(X(I).GE.-300.D0.AND.X(I).LE.-100.D0) THEN
              ZF%R(I)= ((X(I)-(-300.D0))/200.D0)
     &        *ABS(Y(I)-700.D0)/200.D0*AMP_PENTE_LATERALE
            ENDIF
            IF(X(I).GE.-100.D0.AND.X(I).LE.100.D0) THEN
              ZF%R(I)= ABS(Y(I)-700.D0)/200.D0
     &        *AMP_PENTE_LATERALE
            ENDIF
            IF (X(I).GE.100.D0.AND.X(I).LE.300.D0) THEN
              ZF%R(I)= (1.D0-(X(I)-(100.D0))/200.D0)*
     &        ABS(Y(I)-700.D0)/200.D0*AMP_PENTE_LATERALE
            ENDIF
        ELSEIF(Y(I).GT.800.D0) THEN
            IF(X(I).GE.-300.D0.AND.X(I).LE.-100.D0) THEN
              ZF%R(I)=((X(I)-(-300.D0))/200.D0)*
     &        ABS(Y(I)-800.D0)/200.D0*AMP_PENTE_LATERALE
            ENDIF
            IF (X(I).GE.-100.D0.AND.X(I).LE.100.D0) THEN
              ZF%R(I)= ABS(Y(I)-800.D0)/200.D0
     &        *AMP_PENTE_LATERALE
            ENDIF
            IF (X(I).GE.100.D0.AND.X(I).LE.300.D0) THEN
              ZF%R(I)= (1.D0-(X(I)-(100.D0))/200.D0)*
     &        ABS(Y(I)-800.D0)/200.D0*AMP_PENTE_LATERALE
            ENDIF
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
