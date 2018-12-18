!                    ************************
                   SUBROUTINE THERMALBUDGET_ICE2D
!                    ************************
!
     &(NPOIN,U,V,H,SUMPH,PHCL,PHRI,PHPS,PHIB,PHIE,PHIH,PHIP,ANFEM,TW,
     & TINTVL,WINDX,WINDY,AT,MARDAT,MARTIM,PLUIE)

       USE DECLARATIONS_WAQTEL, ONLY : TAIR,TDEW,NEBU,VISBI
!       USE DECLARATIONS_TELEMAC2D, ONLY : AT,MARDAT,MARTIM,PLUIE
       IMPLICIT NONE
       INTEGER,INTENT(IN) :: NPOIN,MARDAT(3),MARTIM(3)
       DOUBLE PRECISION,INTENT(IN) :: ANFEM(NPOIN),TW(NPOIN),U(NPOIN),
     &                                V(NPOIN),H(NPOIN),WINDX(NPOIN),
     &                                WINDY(NPOIN),TINTVL,AT,
     &                                PLUIE(NPOIN)
       DOUBLE PRECISION,INTENT(OUT) :: PHCL(NPOIN),PHRI(NPOIN),
     &                                PHPS(NPOIN),PHIB(NPOIN),
     &                                PHIE(NPOIN),PHIH(NPOIN),
     &                                PHIP(NPOIN),SUMPH(NPOIN)
       INTEGER IW,I,CICE
       DOUBLE PRECISION DH,HWIN,VELMAG,WDMAG

       IW = 0

       DO 10 I = 1, NPOIN
         WDMAG = SQRT(WINDX(I)**2 + WINDY(I)**2)
         VELMAG = SQRT(U(I)**2 + V(I)**2)
         IF (ANFEM(I).GT.0.5) THEN
           ! CONSIDER ICE EFFECTS
           IW = 1
           CICE = 1
           DH = 2*H(I)
           CALL FHC_ICE2D(HWIN,DH,VELMAG,TW(I))
           CALL THERMAL_RICE2D(TAIR%R(I),TW(I),TDEW%R(I),
     &         NEBU,VISBI%R(I),WDMAG,PLUIE(I),
     &         PHCL(I),PHRI(I),
     &         PHPS(I),PHIB(I),PHIE(I),PHIH(I),PHIP(I),
     &         CICE,TINTVL,AT,MARDAT,MARTIM,SUMPH(I))

         ELSE
           ! "OPEN WATER" CONDITIONS, ALBEDO = 0, NO ICE EFFECTS
           IW = 0
           CICE = 0
           DH = 4*H(I)
           CALL FHC_ICE2D(HWIN,DH,VELMAG,TW(I))
           CALL THERMAL_RICE2D(TAIR%R(I),TW(I),TDEW%R(I),
     &         NEBU,VISBI%R(I),WDMAG,PLUIE(I),
     &         PHCL(I),PHRI(I),PHPS(I),PHIB(I),PHIE(I),PHIH(I),PHIP(I),
     &         CICE,TINTVL,AT,MARDAT,MARTIM,SUMPH(I))
         ENDIF

   10 CONTINUE


      RETURN

      END SUBROUTINE THERMALBUDGET_ICE2D