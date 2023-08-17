!                   **************************
                    SUBROUTINE COMPUTE_BC_SEDI
!                   **************************
!
!***********************************************************************
! TELEMAC3D   V8P0                                  02/08/2018
!***********************************************************************
!
!brief    COMPUTES THE BOUNDARY CONDITIONS FOR SUSPENDED SEDIMENTS
!
!history  R.WALTHER & S.PAVAN
!+        02/08/2018
!+        V8P0
!+   Creation of the subroutine
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC3D
!     WARNING: OPTBAN EXIST FOR T3D AND GAIA
      USE DECLARATIONS_GAIA, ONLY:FLUDPT,NSUSP_TEL,NUM_ISUSP_ICLA,
     &            FLUER,SETDEP,IMICFLC,IMACFLC,IMEGFLC,IMICF_MACF,
     &            IMICF_MEGF,NSICLA,FLOC,FLOC_TYPE,MCPBE_VER,
     &            DBPOIN_MCPBE

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ITRAC,IPOIN,I3D,IDMICF,IDMACF,IDMICMAC,IDMEGF,IDMICMEG
      DOUBLE PRECISION, DIMENSION(NPOIN2) ::TATOT,ERORAT1,ERORAT2

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INITIALISATION
!
      CALL OS('X=0     ',X=FLUDPT)
!
!     EROSION FLUX FOR MCPBE FLOCCULATION MODEL
      IF(FLOC.AND.FLOC_TYPE.EQ.3) THEN

        TATOT = 0.D0
        ERORAT1 = 0.D0
        ERORAT2 = 0.D0

        IF(MCPBE_VER.EQ.1) THEN
          IDMICF = NUM_ISUSP_ICLA(IMICFLC-IND_SED+1)
          IDMACF = NUM_ISUSP_ICLA(IMACFLC-IND_SED+1)
          IDMICMAC = NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
          DO IPOIN=1,NPOIN2
            TATOT(IPOIN)=MAX(1.D-6,
     &      TA%ADR(IMICFLC)%P%R(IPOIN)+TA%ADR(IMICF_MACF)%P%R(IPOIN))

            ERORAT1(IPOIN)=TA%ADR(IMICF_MACF)%P%R(IPOIN)/TATOT(IPOIN)
            FLUER%ADR(IDMICMAC)%P%R(IPOIN)=ERORAT1(IPOIN)
     &                                  *FLUER%ADR(IDMICF)%P%R(IPOIN)
            FLUER%ADR(IDMACF)%P%R(IPOIN)=
     &                 FLUER%ADR(IDMICMAC)%P%R(IPOIN)/NC_MAC%R(IPOIN)

            FLUER%ADR(IDMICF)%P%R(IPOIN)=FLUER%ADR(IDMICF)%P%R(IPOIN)
     &                                *(1.D0-ERORAT1(IPOIN))
          ENDDO
          IF(DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
            WRITE(LU,*) 'TOTAL CONC.',TATOT(DBPOIN_MCPBE),
     &                  'ERORAT1',ERORAT1(DBPOIN_MCPBE),
     &                  'NSICLA',NSICLA,
     &                  'NUM_ISUSP_ICLA(IMICFLC)',
     &                   NUM_ISUSP_ICLA(IMICFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMACFLC)',
     &                   NUM_ISUSP_ICLA(IMACFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMICF_MACF)',
     &                   NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
            WRITE(LU,*) 'EROSION_FLUX_MICFLC',
     &                          FLUER%ADR(IDMICF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MACFLC',
     &                          FLUER%ADR(IDMACF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MIC_IN_MAC',
     &                          FLUER%ADR(IDMICMAC)%P%R(DBPOIN_MCPBE)
          ENDIF
        ENDIF
       
        IF(MCPBE_VER.EQ.2) THEN
          IDMICF = NUM_ISUSP_ICLA(IMICFLC-IND_SED+1)
          IDMACF = NUM_ISUSP_ICLA(IMACFLC-IND_SED+1)
          IDMICMAC = NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
          IDMICMEG = NUM_ISUSP_ICLA(IMICF_MEGF-IND_SED+1)
          DO IPOIN=1,NPOIN2
            TATOT(IPOIN)=MAX(1.D-6,TA%ADR(IMICFLC)%P%R(IPOIN)
     &                          +TA%ADR(IMICF_MACF)%P%R(IPOIN)
     &                          +TA%ADR(IMICF_MEGF)%P%R(IPOIN))

            ERORAT1(IPOIN)=TA%ADR(IMICF_MACF)%P%R(IPOIN)/TATOT(IPOIN)
            FLUER%ADR(IDMICMAC)%P%R(IPOIN)=
     &                  ERORAT1(IPOIN)*FLUER%ADR(IDMICF)%P%R(IPOIN)
            FLUER%ADR(IDMACF)%P%R(IPOIN)=
     &               FLUER%ADR(IDMICMAC)%P%R(IPOIN)/NC_MAC%R(IPOIN)

            ERORAT2(IPOIN)=TA%ADR(IMICF_MEGF)%P%R(IPOIN)/TATOT(IPOIN)
            FLUER%ADR(IDMICMEG)%P%R(IPOIN)=
     &                  ERORAT2(IPOIN)*FLUER%ADR(IDMICF)%P%R(IPOIN)

            FLUER%ADR(IDMICF)%P%R(IPOIN)=FLUER%ADR(IDMICF)%P%R(IPOIN)
     &                        *(1.D0-ERORAT1(IPOIN)-ERORAT2(IPOIN))
          ENDDO
          IF(DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
            WRITE(LU,*) 'TOTAL CONC.',TATOT(DBPOIN_MCPBE),
     &                  'ERORAT1',ERORAT1(DBPOIN_MCPBE),
     &                  'NSICLA',NSICLA,
     &                  'NUM_ISUSP_ICLA(IMICFLC)',
     &                   NUM_ISUSP_ICLA(IMICFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMACFLC)',
     &                   NUM_ISUSP_ICLA(IMACFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMICF_MACF)',
     &                   NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMICF_MEGF)',
     &                   NUM_ISUSP_ICLA(IMICF_MEGF-IND_SED+1)
            WRITE(LU,*) 'EROSION_FLUX_MICFLC',
     &                          FLUER%ADR(IDMICF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MACFLC',
     &                          FLUER%ADR(IDMACF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MICF_IN_MACF',
     &                          FLUER%ADR(IDMICMAC)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MICF_IN_MEGF',
     &                          FLUER%ADR(IDMICMEG)%P%R(DBPOIN_MCPBE)
          ENDIF
        ENDIF

        IF(MCPBE_VER.EQ.3) THEN
          IDMICF = NUM_ISUSP_ICLA(IMICFLC-IND_SED+1)
          IDMACF = NUM_ISUSP_ICLA(IMACFLC-IND_SED+1)
          IDMEGF = NUM_ISUSP_ICLA(IMEGFLC-IND_SED+1)
          IDMICMAC = NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1)
          IDMICMEG = NUM_ISUSP_ICLA(IMICF_MEGF-IND_SED+1)
          DO IPOIN=1,NPOIN2
            TATOT(IPOIN)=MAX(1.D-6,TA%ADR(IMICFLC)%P%R(IPOIN)
     &                          +TA%ADR(IMICF_MACF)%P%R(IPOIN)
     &                          +TA%ADR(IMICF_MEGF)%P%R(IPOIN))

            ERORAT1(IPOIN)=TA%ADR(IMICF_MACF)%P%R(IPOIN)/TATOT(IPOIN)
            FLUER%ADR(IDMICMAC)%P%R(IPOIN)=
     &                  ERORAT1(IPOIN)*FLUER%ADR(IDMICF)%P%R(IPOIN)
            FLUER%ADR(IDMACF)%P%R(IPOIN)=
     &               FLUER%ADR(IDMICMAC)%P%R(IPOIN)/NC_MAC%R(IPOIN)

            ERORAT2(IPOIN)=TA%ADR(IMICF_MEGF)%P%R(IPOIN)/TATOT(IPOIN)
            FLUER%ADR(IDMICMEG)%P%R(IPOIN)=
     &                  ERORAT2(IPOIN)*FLUER%ADR(IDMICF)%P%R(IPOIN)
            FLUER%ADR(IDMEGF)%P%R(IPOIN)=
     &               FLUER%ADR(IDMICMEG)%P%R(IPOIN)/NC_MEG%R(IPOIN)

            FLUER%ADR(IDMICF)%P%R(IPOIN)=FLUER%ADR(IDMICF)%P%R(IPOIN)
     &                        *(1.D0-ERORAT1(IPOIN)-ERORAT2(IPOIN))
          ENDDO
          IF(DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
            WRITE(LU,*) 'TOTAL CONC.',TATOT(DBPOIN_MCPBE),
     &                  'ERORAT1',ERORAT1(DBPOIN_MCPBE),
     &                  'NSICLA',NSICLA,
     &                  'NUM_ISUSP_ICLA(IMICFLC)',
     &                   NUM_ISUSP_ICLA(IMICFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMACFLC)',
     &                   NUM_ISUSP_ICLA(IMACFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMICF_MACF)',
     &                   NUM_ISUSP_ICLA(IMICF_MACF-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMEGFLC)',
     &                   NUM_ISUSP_ICLA(IMEGFLC-IND_SED+1),
     &                  'NUM_ISUSP_ICLA(IMICF_MEGF)',
     &                   NUM_ISUSP_ICLA(IMICF_MEGF-IND_SED+1)
            WRITE(LU,*) 'EROSION_FLUX_MICFLC',
     &                          FLUER%ADR(IDMICF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MACFLC',
     &                          FLUER%ADR(IDMACF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MICF_IN_MACF',
     &                          FLUER%ADR(IDMICMAC)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MEGFLC',
     &                          FLUER%ADR(IDMEGF)%P%R(DBPOIN_MCPBE),
     &                  'EROSION_FLUX_MICF_IN_MEGF',
     &                          FLUER%ADR(IDMICMEG)%P%R(DBPOIN_MCPBE)
          ENDIF
        ENDIF

      ENDIF
!
!     DEPOSITION FLUXES ARE NEEDED FOR SOLVING THE MCPBEs
!
      DO ITRAC = IND_SED,IND_SED+NSUSP_TEL-1
        ISUSP=ITRAC-IND_SED+1
          IF(SIGMAG.OR.OPTBAN.EQ.1) THEN
            DO IPOIN=1,NPOIN2
              IF(IPBOT%I(IPOIN).NE.NPLAN-1) THEN
!               DEPOSITION ON THE FIRST FREE PLANE WITH LOCAL VELOCITY
                I3D=IPOIN+IPBOT%I(IPOIN)*NPOIN2
                FLUDPT%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(IPOIN) =
     &             WCHU%ADR(ITRAC)%P%R(I3D)
!
!             FLUER RECEIVED FROM GAIA
              ELSE
                FLUDPT%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(IPOIN) = 0.D0
                FLUER%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(IPOIN) = 0.D0
              ENDIF
            ENDDO
          ELSE
            DO IPOIN=1,NPOIN2
              FLUDPT%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(IPOIN) =
     &           WCHU%ADR(ITRAC)%P%R(IPOIN)
            ENDDO
          ENDIF
!         ONLY CALCULATE ATABOF AND BTABOF IF NOT USING SETDEP=1
          IF(SETDEP.NE.1) THEN
            DO IPOIN=1,NPOIN2
              ATABOF%ADR(ITRAC)%P%R(IPOIN) =
     &             -FLUDPT%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(IPOIN)
              BTABOF%ADR(ITRAC)%P%R(IPOIN) =
     &             FLUER%ADR(NUM_ISUSP_ICLA(ISUSP))%P%R(IPOIN)
            ENDDO
            ATABOF%ADR(ITRAC)%P%TYPR='Q'
            BTABOF%ADR(ITRAC)%P%TYPR='Q'
          ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
