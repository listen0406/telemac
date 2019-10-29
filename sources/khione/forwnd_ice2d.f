!                    *****************
                  SUBROUTINE FORWND_ICE2D
!                    *****************
!
     & (K,ICHKBY,ALPHA1,ALPHA2,ANP,WNDX,WNDY,WNDFT,WNDFN,WDCA,KNP)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: K,ICHKBY,KNP
      DOUBLE PRECISION, INTENT(IN) :: ALPHA1,ALPHA2,WNDX,WNDY,WDCA,
     &                                ANP(KNP)
      DOUBLE PRECISION, INTENT(OUT) :: WNDFT,WNDFN

      DOUBLE PRECISION:: VAT,VAN,VA,RHOAIR

      RHOAIR = 1.292
!     CALCULATE WIND DRAG
      IF (ICHKBY.EQ.0) THEN
         VAT= WNDX
         VAN= WNDY
      ELSE
         VAT=WNDX*ALPHA1+WNDY*ALPHA2
         VAN=-WNDX*ALPHA2+WNDY*ALPHA1
      ENDIF

      VA=SQRT(WNDX**2+WNDY**2)
      WNDFT=RHOAIR*WDCA*VA*VAT*ANP(K)
      WNDFN=RHOAIR*WDCA*VA*VAN*ANP(K)

      RETURN
      END SUBROUTINE FORWND_ICE2D