!                    **************************
                     SUBROUTINE FLOC_WCHU_2CPBE
!                    **************************
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    COMPUTE SETTLING VELOCITY FOR MCPBE FLOCCULATION MODEL
!+              THIS SUBROUTINE IS ONLY USED FOR 2CPBE CASE.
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
      USE DECLARATIONS_TELEMAC3D, ONLY: PRIVE,RHO0,NPOIN3,TA,WCHU,H,
     &                                  FLOCMAC_DEN,FLOCMAC_DIA,NC_MAC,
     &                                  NPOIN2,NPLAN,LT,LISPRD
      USE DECLARATIONS_GAIA, ONLY: HINDER,IMICFLC,IMACFLC,IMICF_MACF,
     &                        FRACDIM_MAC,FLOCMIC_DIAFIX,FLOCMIC_DEN,
     &                        DBPOIN_MCPBE,NC1_MAX
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN2,IPLAN,IPOIN
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: NC, CVOL, REP
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: PHI_HSP, PHI_HSF
      DOUBLE PRECISION, PARAMETER :: DVISC_W = 1.02D-3
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DO IPLAN = 1,NPLAN
       DO IPOIN2 = 1,NPOIN2

        IF(H%R(IPOIN2).LT.1.D-2) THEN
          CONTINUE
        ELSE

         IPOIN=IPOIN2+(IPLAN-1)*NPOIN2

         NC(IPOIN) = 
     &      TA%ADR(IMICF_MACF)%P%R(IPOIN)/TA%ADR(IMACFLC)%P%R(IPOIN)
         IF(ISNAN(NC(IPOIN)).OR.NC(IPOIN).GT.HUGE(NC(IPOIN))) THEN
           NC(IPOIN)=NC_MAC%R(IPOIN)
         ENDIF

         NC_MAC%R(IPOIN) = MIN(MAX(NC(IPOIN),2.D0),NC1_MAX)
  
         FLOCMAC_DEN%R(IPOIN) = RHO0+(FLOCMIC_DEN-RHO0)
     &                      *NC_MAC%R(IPOIN)**(1.D0-3.D0/FRACDIM_MAC)

         FLOCMAC_DIA%R(IPOIN) = 
     &             NC_MAC%R(IPOIN)**(1.D0/FRACDIM_MAC)*FLOCMIC_DIAFIX

         CVOL(IPOIN) = (TA%ADR(IMICFLC)%P%R(IPOIN)
     &                 +TA%ADR(IMICF_MACF)%P%R(IPOIN))/(FLOCMIC_DEN)
  
         IF(HINDER) THEN
            PHI_HSP(IPOIN) = (1.D0-CVOL(IPOIN))**4.D0
         ELSE
            PHI_HSP(IPOIN) = 1.D0
         ENDIF  
  
         WCHU%ADR(IMICFLC)%P%R(IPOIN) = 
     &                       (1.D0/18.D0*9.81*(FLOCMIC_DEN-RHO0)
     &                       *FLOCMIC_DIAFIX**2.D0)/DVISC_W

         WCHU%ADR(IMICFLC)%P%R(IPOIN) = 
     &                    PHI_HSP(IPOIN)*WCHU%ADR(IMICFLC)%P%R(IPOIN)
  
         IF(HINDER) THEN
            PHI_HSF(IPOIN) = (1.D0-CVOL(IPOIN))**4.D0
         ELSE
            PHI_HSF(IPOIN) = 1.D0
         ENDIF
  
         REP(IPOIN) = FLOCMAC_DIA%R(IPOIN)
     &                      *WCHU%ADR(IMACFLC)%P%R(IPOIN)*RHO0/DVISC_W
         WCHU%ADR(IMACFLC)%P%R(IPOIN) = 
     &                      1.D0/18.D0*9.81*(FLOCMIC_DEN-RHO0)/DVISC_W
     &                      *FLOCMIC_DIAFIX**(3.D0-FRACDIM_MAC)
     &                      *FLOCMAC_DIA%R(IPOIN)**(FRACDIM_MAC-1.D0)
     &                      /(1.D0+0.15D0*REP(IPOIN)**0.687D0)

         WCHU%ADR(IMACFLC)%P%R(IPOIN) = 
     &                    PHI_HSF(IPOIN)*WCHU%ADR(IMACFLC)%P%R(IPOIN)

         WCHU%ADR(IMICF_MACF)%P%R(IPOIN)=WCHU%ADR(IMACFLC)%P%R(IPOIN)
  
!        WRITE INTO RESULTS
         PRIVE%ADR(1)%P%R(IPOIN)=FLOCMAC_DIA%R(IPOIN)
         PRIVE%ADR(2)%P%R(IPOIN)=FLOCMAC_DEN%R(IPOIN)
         PRIVE%ADR(3)%P%R(IPOIN)=WCHU%ADR(IMACFLC)%P%R(IPOIN)

        ENDIF
 
       ENDDO
      ENDDO

      IF (DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
        WRITE(LU,*) 'WCHU_MICFLC',WCHU%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &              'WCHU_MACFLC',WCHU%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &       'WCHU_MIC_IN_MAC',WCHU%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &              'NC',NC_MAC%R(DBPOIN_MCPBE),'REP',REP(IPOIN),
     &              'TA_MICFLC',TA%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &              'TA_MACFLC',TA%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &              'TA_MICMAC',TA%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &              'FLOCMAC_DEN',FLOCMAC_DEN%R(DBPOIN_MCPBE),
     &              'FLOCMAC_DIA',FLOCMAC_DIA%R(DBPOIN_MCPBE)
      ENDIF
!
!-----------------------------------------------------------------------
!
!-----------------------------------------------------------------------
!
      RETURN
      END