!                    *******************************
                     SUBROUTINE FLOC_WCHU_3CPBE_VAR2
!                    *******************************
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    COMPUTE SETTLING VELOCITY FOR MCPBE FLOCCULATION MODEL
!+              THIS SUBROUTINE IS ONLY USED FOR 3CPBE CASE.
!
!history  QILONG BI, BJ. LEE & X.SHEN
!+        09/05/19
!+        V8P1
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN3          |-->| NUMBER OF POINTS IN 3D MESH
!| TA              |-->| TRACER (CONCENTRATIONS OF FLOCS)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC3D, ONLY: NPOIN3,TA,WCHU,FLOCMIC_DIA,
     &                                  FLOCMAC_DEN,FLOCMAC_DIA,PRIVE,
     &                                  FLOCMEG_DEN,FLOCMEG_DIA,RHO0,
     &                                  NPLAN,NPOIN2,NC_MEG,NC_MAC,
     &                                  LT,LISPRD
      USE DECLARATIONS_GAIA, ONLY: MCPBE_VER,HINDER,IMICFLC,IMACFLC,
     &                    IMEGFLC,IMICF_MACF,IMICF_MEGF,FRACDIM_MAC,
     &                    FRACDIM_MEG,FLOCMIC_DEN,FLOCMEG_DIAFIX,
     &                    FLOCMIC_DIAFIX,DBPOIN_MCPBE,NC1_MAX,NC2_MAX
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN,IPLAN,IPOIN2
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: NC1,NC2,CVOL,PHI_HS
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: REP_MAC,REP_MEG
      DOUBLE PRECISION, PARAMETER :: DVISC_W = 1.02D-3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO IPLAN = 1,NPLAN
       DO IPOIN2 = 1,NPOIN2

        IPOIN=IPOIN2+(IPLAN-1)*NPOIN2
        FLOCMIC_DIA%R(IPOIN) = FLOCMIC_DIAFIX

!       3CPBE WITH VARYING MEGAFLOCS        
        NC1(IPOIN) =  
     &        TA%ADR(IMICF_MACF)%P%R(IPOIN)/TA%ADR(IMACFLC)%P%R(IPOIN)
        IF(ISNAN(NC1(IPOIN)).OR.NC1(IPOIN).GT.HUGE(NC1(IPOIN))) THEN
          NC1(IPOIN)=NC_MAC%R(IPOIN)
        ENDIF
        NC_MAC%R(IPOIN) = MIN(MAX(NC1(IPOIN),2.D0),NC1_MAX)
        FLOCMAC_DEN%R(IPOIN) = RHO0+(FLOCMIC_DEN-RHO0)
     &                        *NC_MAC%R(IPOIN)**(1.D0-3.D0/FRACDIM_MAC)
        FLOCMAC_DIA%R(IPOIN) = 
     &         NC_MAC%R(IPOIN)**(1.D0/FRACDIM_MAC)*FLOCMIC_DIA%R(IPOIN)

        NC2(IPOIN) = 
     &        TA%ADR(IMICF_MEGF)%P%R(IPOIN)/TA%ADR(IMEGFLC)%P%R(IPOIN)
        IF(ISNAN(NC2(IPOIN)).OR.NC2(IPOIN).GT.HUGE(NC2(IPOIN))) THEN
          NC2(IPOIN)=NC_MEG%R(IPOIN)
        ENDIF
        NC_MEG%R(IPOIN) = 
     &              MIN(MAX(NC2(IPOIN),2.D0*NC_MAC%R(IPOIN)),NC2_MAX)
        FLOCMEG_DEN%R(IPOIN) = RHO0+(FLOCMIC_DEN-RHO0)
     &                        *NC_MEG%R(IPOIN)**(1.D0-3.D0/FRACDIM_MEG)
        FLOCMEG_DIA%R(IPOIN) = 
     &         NC_MEG%R(IPOIN)**(1.D0/FRACDIM_MEG)*FLOCMIC_DIA%R(IPOIN)

        CVOL(IPOIN) = (TA%ADR(IMICFLC)%P%R(IPOIN)
     &                +TA%ADR(IMICF_MACF)%P%R(IPOIN)
     &                +TA%ADR(IMICF_MEGF)%P%R(IPOIN))/FLOCMIC_DEN

!       SETTLING VELOCITY WITH/WITHOUT HINDERED SETTLING
        IF(HINDER) THEN
          PHI_HS(IPOIN) = (1.D0-MIN(CVOL(IPOIN),0.7D0))**5.5D0
        ELSE
          PHI_HS(IPOIN) = 1.D0
        ENDIF

        REP_MAC(IPOIN) = FLOCMAC_DIA%R(IPOIN)
     &                      *WCHU%ADR(IMACFLC)%P%R(IPOIN)*RHO0/DVISC_W
        REP_MEG(IPOIN) = FLOCMEG_DIA%R(IPOIN)
     &                      *WCHU%ADR(IMEGFLC)%P%R(IPOIN)*RHO0/DVISC_W

        WCHU%ADR(IMICFLC)%P%R(IPOIN) = 
     &                  1.D0/18.D0*9.81*(FLOCMIC_DEN-RHO0)/DVISC_W
     &                      *(FLOCMIC_DIA%R(IPOIN)**2.D0)
        WCHU%ADR(IMACFLC)%P%R(IPOIN) = 
     &                  1.D0/18.D0*9.81*(FLOCMIC_DEN-RHO0)/DVISC_W
     &                      *FLOCMIC_DIA%R(IPOIN)**(3.D0-FRACDIM_MAC)
     &                      *FLOCMAC_DIA%R(IPOIN)**(FRACDIM_MAC-1.D0)
     &                      /(1.D0+0.15D0*REP_MAC(IPOIN)**0.687D0)
        WCHU%ADR(IMEGFLC)%P%R(IPOIN) = 
     &                  1.D0/18.D0*9.81*(FLOCMIC_DEN-RHO0)/DVISC_W
     &                      *FLOCMIC_DIA%R(IPOIN)**(3.D0-FRACDIM_MEG)
     &                      *FLOCMEG_DIA%R(IPOIN)**(FRACDIM_MEG-1.D0)
     &                      /(1.D0+0.15D0*REP_MEG(IPOIN)**0.687D0)

        WCHU%ADR(IMICFLC)%P%R(IPOIN) = PHI_HS(IPOIN)*
     &                                    WCHU%ADR(IMICFLC)%P%R(IPOIN)
        WCHU%ADR(IMACFLC)%P%R(IPOIN) = PHI_HS(IPOIN)*
     &                                    WCHU%ADR(IMACFLC)%P%R(IPOIN)
        WCHU%ADR(IMEGFLC)%P%R(IPOIN) = PHI_HS(IPOIN)*
     &                                    WCHU%ADR(IMEGFLC)%P%R(IPOIN)

        WCHU%ADR(IMICF_MACF)%P%R(IPOIN) = WCHU%ADR(IMACFLC)%P%R(IPOIN)
        WCHU%ADR(IMICF_MEGF)%P%R(IPOIN) = WCHU%ADR(IMEGFLC)%P%R(IPOIN)

!       WRITE INTO RESULTS
        PRIVE%ADR(1)%P%R(IPOIN)=FLOCMAC_DIA%R(IPOIN)
        PRIVE%ADR(2)%P%R(IPOIN)=FLOCMEG_DIA%R(IPOIN)
        PRIVE%ADR(3)%P%R(IPOIN)=WCHU%ADR(IMACFLC)%P%R(IPOIN)
        PRIVE%ADR(4)%P%R(IPOIN)=WCHU%ADR(IMEGFLC)%P%R(IPOIN)
    
       ENDDO
      ENDDO

      IF (DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
        WRITE(LU,*) 'WCHU_MICFLC',WCHU%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &        'WCHU_MACFLC',WCHU%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &        'WCHU_MIC_IN_MAC',WCHU%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &        'WCHU_MEGFLC',WCHU%ADR(IMEGFLC)%P%R(DBPOIN_MCPBE),
     &        'WCHU_MIC_IN_MEG',WCHU%ADR(IMICF_MEGF)%P%R(DBPOIN_MCPBE),
     &        'NC_MAC',NC1(DBPOIN_MCPBE),'NC_MEG',NC2(DBPOIN_MCPBE),
     &        'REP_MAC',REP_MAC(DBPOIN_MCPBE),
     &        'REP_MEG',REP_MEG(DBPOIN_MCPBE),
     &        'TA_MICFLC',TA%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &        'TA_MACFLC',TA%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &        'TA_MIC_IN_MAC',TA%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &        'TA_MEGFLC',TA%ADR(IMEGFLC)%P%R(DBPOIN_MCPBE),
     &        'TA_MIC_IN_MEG',TA%ADR(IMICF_MEGF)%P%R(DBPOIN_MCPBE),
     &        'FLOCMAC_DEN',FLOCMAC_DEN%R(DBPOIN_MCPBE),
     &        'FLOCMAC_DIA',FLOCMAC_DIA%R(DBPOIN_MCPBE),
     &        'FLOCMEG_DEN',FLOCMEG_DEN%R(DBPOIN_MCPBE),
     &        'FLOCMEG_DIA',FLOCMEG_DIA%R(DBPOIN_MCPBE)
      ENDIF
!
!-----------------------------------------------------------------------
!
!-----------------------------------------------------------------------
!
      RETURN
      END