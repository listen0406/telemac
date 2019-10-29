!                    *****************
                  SUBROUTINE SETKRN_ICE2D
!                    *****************
!
     & (KCNT,NXT,W,DWX,DWY,KRNJB,PW,PDWX,PDWY,NXTP)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KCNT,KRNJB,NXT
      INTEGER, INTENT(OUT) :: NXTP(*)
      DOUBLE PRECISION, INTENT(IN) :: DWX,DWY,W
      DOUBLE PRECISION, INTENT(OUT) ::  PW(*),PDWX(*),PDWY(*)

      PW(KCNT)=W
      PDWX(KCNT)=DWX
      PDWY(KCNT)=DWY
      NXTP(KCNT)=NXT*10+KRNJB

      RETURN
      END SUBROUTINE SETKRN_ICE2D