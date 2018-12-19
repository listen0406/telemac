!                    ************************
                   SUBROUTINE PRETHERMAL_ICE2D
!                    ************************
!
     &(NPOIN,U,V,H,SUMPH,TCR,VZ,VB,WS,ANFEM,TW,TINTVL,WINDX,WINDY,
     & CHESTR,LINKED,MAXLNK,MAXNOD,AIRE,NELEM)

       USE DECLARATIONS_WAQTEL, ONLY : TAIR
       USE DECLARATIONS_KHIONE, ONLY: GRAVT,RHOAIR,RHOW,HWA
!       USE DECLARATIONS_TELEMAC2D, ONLY : AT,MARDAT,MARTIM,PLUIE
       IMPLICIT NONE
       INTEGER,INTENT(IN) :: NPOIN,MAXLNK,MAXNOD,LINKED(MAXLNK,MAXNOD),
     &                       NELEM
       DOUBLE PRECISION,INTENT(IN) :: ANFEM(NPOIN),TW(NPOIN),U(NPOIN),
     &                                V(NPOIN),H(NPOIN),WINDX(NPOIN),
     &                                WINDY(NPOIN),TINTVL,SUMPH(NPOIN),
     &                                CHESTR(NPOIN),AIRE(NELEM)
       DOUBLE PRECISION,INTENT(OUT) :: TCR(NPOIN),VB(NPOIN),VZ(NPOIN),
     &                                 WS(NPOIN)
       INTEGER I
       DOUBLE PRECISION WS2,B,WMA,CSTAR,CWSTAR,CD,R,VZ31,VZ32,WDMAG,
     &                  BL(NPOIN)

       CALL GETB_ICE2D(NPOIN,LINKED,MAXLNK,MAXNOD,AIRE,NELEM,BL)
       DO 10 I = 1, NPOIN
          WDMAG = WINDX(I)**2.0 + WINDY(I)**2.0
          WDMAG = WDMAG**0.5
          WS2 = U(I) * U(I) + V(I) * V(I) + 0.000001
          WS(I) = SQRT(WS2)

          B = -0.9 + 5.87 * LOG( 2.0 * BL( I ) )
          TCR(I) = TW(I) + SUMPH(I) / (1130 * WS(I) + B * WDMAG)
          IF (TCR(I).LT.0.3*TAIR%R(I).AND.TAIR%R(I).LT.0.0) THEN
            TCR(I) = 0.3 * TAIR%R(I)
          ENDIF
          IF (SUMPH(I).GT.0.0) TCR(I) = TAIR%R(I)
          VB(I) = -0.025 * TCR(I) + 0.005
          IF (VB(I).LT.0.0) VB(I) = 0.0
          CSTAR = 0.25
          CWSTAR = 1.0
          CD = 1.3E-3
          R = H(I)
          IF (R.LE.0.0) THEN
              R = 0.05
          END IF
          VZ31 = (SQRT(CSTAR*GRAVT)*WS(I)*CHESTR(I)/R**(1.0/6.0))**3.0
          VZ32 = CWSTAR * (CD * RHOAIR / RHOW)**(1.5) * WDMAG**3.0
          VZ(I) = (VZ31 + VZ32)**(1.0 / 3.0)
   10	CONTINUE

      RETURN

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      CONTAINS
!
!-----------------------------------------------------------------------
!
        SUBROUTINE GETB_ICE2D
     &          (NPOIN,LINKED,MAXLNK,MAXNOD,AIRE,NELEM,BL)

        IMPLICIT NONE
        INTEGER,INTENT(IN) :: NPOIN,NELEM,MAXLNK,MAXNOD,
     &                        LINKED(MAXLNK,MAXNOD)
        DOUBLE PRECISION,INTENT(IN) :: AIRE(NELEM)
        DOUBLE PRECISION,INTENT(OUT) :: BL(NPOIN)
        DOUBLE PRECISION ANODE(NPOIN)
        INTEGER I,K,IE

       DO 20 I = 1, NPOIN
            ANODE(I) = 0.0
            DO 10 K = 1, 10
               IE = LINKED(K,I)
               IF(IE.EQ.0) GO TO 10
               ANODE(I) = ANODE(I) + AIRE(IE)/3.0
   10       CONTINUE
        IF (ANODE(I).GT.0.0) THEN
          BL(I) = SQRT(ANODE(I))
        ELSE
          WRITE(*,*) 'NEGATIVE TOTAL ELEMENT AREA'
          STOP
        END IF
   20  CONTINUE

       RETURN
       END SUBROUTINE GETB_ICE2D

!-----------------------------------------------------------------------

      END SUBROUTINE PRETHERMAL_ICE2D
