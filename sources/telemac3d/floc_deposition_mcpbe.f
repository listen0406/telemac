!                    ********************************
                     SUBROUTINE FLOC_DEPOSITION_MCPBE
!                    ********************************
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    TREATMENT OF DEPOSITION FLUXES FOR MCPBE FLOCCULATION MODEL
!+        THIS SUBROUTINE ISUSED FOR BOTH 2CPBE AND 3CPBE CASES.
!
!history  QILONG BI
!+        09/05/19
!+        V8P1
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN3          |-->| NUMBER OF POINTS IN 3D MESH
!| TA              |-->| TRACER (CONCENTRATIONS OF FLOCS)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_GAIA, ONLY: NSUSP_TEL,DBPOIN_MCPBE,FLUDP,FLUER,
     &               NUM_ISUSP_ICLA,MCPBE_VER,IMICFLC,IMACFLC,IMEGFLC,
     &               IMICF_MACF,IMICF_MEGF
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IDMICF,IDMACF,IDMICMAC,IDMEGF,IDMICMEG
      INTEGER ITRAC,IPOIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     TREATMENT OF DEPOSITION FLUX BEFORE BED EVOLUTION
!     ALL THE DEPOSITION FLUXES ARE AGGREGATED IN MICROFLOCS

      IF(NSUSP_TEL.GT.0.AND.DBPOIN_MCPBE.GT.0
     &                     .AND.MOD(LT,LISPRD).EQ.0) THEN
        WRITE(LU,*) '-------------------------------------------'
        WRITE(LU,*) 'AT TIME',AT,'BEFORE TREATMENT'
        WRITE(LU,*) '-------------------------------------------'
        DO ITRAC=IND_SED, IND_SED+NSUSP_TEL-1
          ISUSP=ITRAC-IND_SED+1
          WRITE(LU,*) 'EROSION DEPOSITION FLUX OF TRACER ',ITRAC
          WRITE(LU,*) 'ISUSP',ISUSP,NAMETRAC(ITRAC)(1:16),
     &              'NUM_ISUSP_ICLA',NUM_ISUSP_ICLA(ISUSP),'FLUDP',
     &              FLUDP%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(DBPOIN_MCPBE),
     &              'TA',TA%ADR(ITRAC)%P%R(DBPOIN_MCPBE),
     &              'WCHU',WCHU%ADR(ITRAC)%P%R(DBPOIN_MCPBE),'FLUER',
     &              FLUER%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(DBPOIN_MCPBE)
        ENDDO
      ENDIF

!     TREATMENT OF DEPOSITION FLUX FOR 2CPBE MODEL
      IF(MCPBE_VER.EQ.1) THEN
         IDMICF = NUM_ISUSP_ICLA(IMICFLC-IND_SED+1)
         IDMACF = NUM_ISUSP_ICLA(IMACFLC-IND_SED+1)
         IDMICMAC = NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
        DO IPOIN=1,NPOIN2
!         MIC_IN_MAC deposition flux is added to MIC
          FLUDP%ADR(IDMICF)%P%R(IPOIN)=
     &                     FLUDP%ADR(IDMICF)%P%R(IPOIN)
     &                    +FLUDP%ADR(IDMICMAC)%P%R(IPOIN)
!         MAC and MIC_IN_MAC deposition fluxes are set to zero
          FLUDP%ADR(IDMACF)%P%R(IPOIN)=0.D0
          FLUDP%ADR(IDMICMAC)%P%R(IPOIN)=0.D0
        ENDDO
      ENDIF

      IF(MCPBE_VER.EQ.2) THEN
         IDMICF = NUM_ISUSP_ICLA(IMICFLC-IND_SED+1)
         IDMACF = NUM_ISUSP_ICLA(IMACFLC-IND_SED+1)
         IDMICMAC = NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
         IDMICMEG = NUM_ISUSP_ICLA(IMICF_MEGF-IND_SED+1)
        DO IPOIN=1,NPOIN2
!         MIC_IN_MAC and MIC_IN_MEG deposition flux is added to MIC
          FLUDP%ADR(IDMICF)%P%R(IPOIN)=
     &                     FLUDP%ADR(IDMICF)%P%R(IPOIN)
     &                    +FLUDP%ADR(IDMICMAC)%P%R(IPOIN)
     &                    +FLUDP%ADR(IDMICMEG)%P%R(IPOIN)
!         MAC and MEG flocs deposition flux is set to zero
          FLUDP%ADR(IDMACF)%P%R(IPOIN)=0.D0
          FLUDP%ADR(IDMICMAC)%P%R(IPOIN)=0.D0
          FLUDP%ADR(IDMICMEG)%P%R(IPOIN)=0.D0
        ENDDO
      ENDIF

      IF(MCPBE_VER.EQ.3) THEN
         IDMICF = NUM_ISUSP_ICLA(IMICFLC-IND_SED+1)
         IDMACF = NUM_ISUSP_ICLA(IMACFLC-IND_SED+1)
         IDMEGF = NUM_ISUSP_ICLA(IMEGFLC-IND_SED+1)
         IDMICMAC = NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
         IDMICMEG = NUM_ISUSP_ICLA(IMICF_MEGF-IND_SED+1)
        DO IPOIN=1,NPOIN2
!         MIC_IN_MAC and MIC_IN_MEG deposition flux is added to MIC
          FLUDP%ADR(IDMICF)%P%R(IPOIN)=
     &                     FLUDP%ADR(IDMICF)%P%R(IPOIN)
     &                    +FLUDP%ADR(IDMICMAC)%P%R(IPOIN)
     &                    +FLUDP%ADR(IDMICMEG)%P%R(IPOIN)
!         MAC and MEG flocs deposition flux is set to zero
          FLUDP%ADR(IDMACF)%P%R(IPOIN)=0.D0
          FLUDP%ADR(IDMEGF)%P%R(IPOIN)=0.D0
          FLUDP%ADR(IDMICMAC)%P%R(IPOIN)=0.D0
          FLUDP%ADR(IDMICMEG)%P%R(IPOIN)=0.D0
        ENDDO
      ENDIF

      IF(NSUSP_TEL.GT.0.AND.DBPOIN_MCPBE.GT.0
     &                     .AND.MOD(LT,LISPRD).EQ.0) THEN
        WRITE(LU,*) '-------------------------------------------'
        WRITE(LU,*) 'AT TIME',AT,'AFTER TREATMENT'
        WRITE(LU,*) '-------------------------------------------'    
        DO ITRAC=IND_SED, IND_SED+NSUSP_TEL-1
          ISUSP=ITRAC-IND_SED+1
          WRITE(LU,*) 'EROSION DEPOSITION FLUX OF TRACER ',ITRAC
          WRITE(LU,*) 'ISUSP',ISUSP,NAMETRAC(ITRAC)(1:16),
     &              'NUM_ISUSP_ICLA',NUM_ISUSP_ICLA(ISUSP),'FLUDP',
     &              FLUDP%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(DBPOIN_MCPBE),
     &              'TA',TA%ADR(ITRAC)%P%R(DBPOIN_MCPBE),
     &              'WCHU',WCHU%ADR(ITRAC)%P%R(DBPOIN_MCPBE),'FLUER',
     &              FLUER%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(DBPOIN_MCPBE)
        ENDDO
      ENDIF

      RETURN
      END