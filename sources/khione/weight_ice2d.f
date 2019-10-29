!                    *****************
                  SUBROUTINE WEIGHT_ICE2D
!                    *****************
!
     &(K,XC,YC,AIRE,NELEM,A1,A2,A3,B1,B2,B3,C1,C2,C3,PHI1,PHI2,
     & PHI3,ICHK)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: NELEM,K
      DOUBLE PRECISION, INTENT(IN) :: XC,YC,AIRE(NELEM)
      DOUBLE PRECISION, INTENT(IN) ::
     & A1(NELEM),A2(NELEM),A3(NELEM),B1(NELEM),
     & B2(NELEM),B3(NELEM),C1(NELEM),C2(NELEM),C3(NELEM)
      INTEGER, INTENT(OUT) :: ICHK
      DOUBLE PRECISION, INTENT(OUT) :: PHI1,PHI2,PHI3
      DOUBLE PRECISION:: DELTA,A1I,A2I,A3I,B1I,B2I,B3I,VCHKU,VCHKL

!     CHECK PARCEL(XC,YC) INSIDE ELEMENT K OR NOT
      
      VCHKU = 1.0
      VCHKL = 0.0

      DELTA = AIRE(K)
      A1I =  A1(K)
      A2I =  A2(K)
      A3I =  A3(K)
      B1I =  B1(K)
      B2I =  B2(K)
      B3I =  B3(K)
      PHI1 = 0.5 * ( C1(K) + B1I*XC + A1I*YC ) / DELTA
      PHI2 = 0.5 * ( C2(K) + B2I*XC + A2I*YC ) / DELTA
      PHI3 = 0.5 * ( C3(K) + B3I*XC + A3I*YC ) / DELTA
      IF(PHI1.GT.VCHKU.OR.PHI2.GT.VCHKU.OR.PHI3.GT.VCHKU.OR.
     &  PHI1.LT.VCHKL.OR.PHI2.LT.VCHKL.OR.PHI3.LT.VCHKL) THEN
        ICHK=0
      ELSE
        ICHK = 1
      ENDIF

      RETURN
      END SUBROUTINE WEIGHT_ICE2D