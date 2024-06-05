!                    ****************************
                     SUBROUTINE USER_CONDI3D_TRAC
!                    ****************************
!
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    USER INITIALISES TRACER(S)
!
!history  C.-T. PHAM (LNHE)
!+        24/03/2017
!+        V7P3
!+   Creation from not splitted CONDIM
!+   Called by CONDIM
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TELEMAC3D, EX_USER_CONDI3D_TRAC => USER_CONDI3D_TRAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER I
      INTEGER J,IPLAN
!
!-----------------------------------------------------------------------
!
!! nd-PLG initialisation des traceurs
!! Traceur 1 = temperature
!! Traceur 2 = salinite
!
!  TRACERS AED
!
! TR3: OXY_oxy            mmol/m3      
! TR4: CAR_dic            mmol/m3      
! TR5: CAR_pH             mmol/m3      
! TR6: CAR_ch4            mmol/m3      
! TR7: SIL_rsi            mmol/m3      
! TR8: NIT_amm            mmol/m3      
! TR9: NIT_nit            mmol/m3      
! TR10: PHS_frp            mmol/m3      
! TR11: OGM_doc            mmol/m3      
! TR12: OGM_poc            mmol/m3      
! TR13: OGM_don            mmol/m3      
! TR14: OGM_pon            mmol/m3      
! TR15: OGM_dop            mmol/m3      
! TR16: OGM_pop            mmol/m3      
! TR17: OGM_docr           mmol/m3      
! TR18: OGM_donr           mmol/m3      
! TR19: OGM_dopr           mmol/m3      
! TR20: OGM_cpom           mmol/m3      
! TR21: PHY_grn            mmol/m3      
! TR21: PHY_grn            mmol/m3 
! TR22: PHY_IN             mmol/m3 
! TR23: PHY_IP             mmol/m3 
! TR24: TRC_ss1            mmol/m3
! TR25: Ret                mmol/m3  
! 
      DO I = 1 , NPOIN2
        DO IPLAN = 1 , NPLAN
          J = I + (IPLAN-1)*NPOIN2
!! Initialisation uniforme dans l'ensemble du modele 
          TA%ADR(1)%P%R(J) = 4.D0      
c$$$          TA%ADR(2)%P%R(J) = 20.D0  
c$$$          TA%ADR(3)%P%R(J) = 180.D0  ! Oxy
c$$$          TA%ADR(7)%P%R(J) = 1.D0   ! Si
c$$$          TA%ADR(8)%P%R(J) = 0.2D0  ! NH4
c$$$          TA%ADR(9)%P%R(J) = 0.055D0  ! NO3
c$$$          TA%ADR(10)%P%R(J) = 0.075D0  ! PO4
c$$$          TA%ADR(11)%P%R(J) = 208.D0  ! DOC
c$$$          TA%ADR(12)%P%R(J) = 208.D0  ! POC
c$$$          TA%ADR(13)%P%R(J) = 24.D0  ! DON
c$$$          TA%ADR(14)%P%R(J) = 24.D0 ! PON
c$$$          TA%ADR(15)%P%R(J) = 1.1D0 ! DOP
c$$$          TA%ADR(16)%P%R(J) = 1.1D0  ! POP
c$$$          TA%ADR(21)%P%R(J) = 0.2D0  ! Phyto
          IF(Z(J).LE.-8.D0) THEN 
!! Initialisation fond de l'etang (limite 8 metres)
            TA%ADR(1)%P%R(J) = 4.D0
c$$$            TA%ADR(2)%P%R(J) = 34.D0
c$$$            TA%ADR(3)%P%R(J) = 150.D0  ! Oxy
c$$$            TA%ADR(7)%P%R(J) = 8.9D0   ! Si
c$$$            TA%ADR(8)%P%R(J) = 1.9D0   ! NH4
c$$$            TA%ADR(9)%P%R(J) = 0.18D0  ! NO3
c$$$            TA%ADR(10)%P%R(J) = 0.21D0  ! PO4
c$$$            TA%ADR(11)%P%R(J) = 157.D0  ! DOC
c$$$            TA%ADR(12)%P%R(J) = 157.D0  ! POC
c$$$            TA%ADR(13)%P%R(J) = 21.6D0  ! DON
c$$$            TA%ADR(14)%P%R(J) = 21.6D0  ! PON
c$$$            TA%ADR(15)%P%R(J) = 0.076D0 ! DOP
c$$$            TA%ADR(16)%P%R(J) = 0.076D0 ! POP
c$$$            TA%ADR(21)%P%R(J) = 84.D0   ! Phyto
          ENDIF
        ENDDO
      ENDDO
!!
!
!-----------------------------------------------------------------------
!
      RETURN
      END
