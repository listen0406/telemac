!                    ******************************
                     SUBROUTINE FLOC_KINETICS_2CPBE
!                    ******************************
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    COMPUTE FLOCCULATION KINETICS FOR MCPBE FLOCCULATION MODEL
!+               THIS SUBROUTINE IS ONLY USED FOR 2CPBE CASE.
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
      USE DECLARATIONS_GAIA
      USE DECLARATIONS_TELEMAC3D, ONLY: NPOIN3,TA,S0TA,S1TA,DNUVIV,EP,
     &                                  FLOCMAC_DIA,RHO0,WCHU,NPOIN2,
     &                                  UETCAR,H,NC_MAC,NPLAN,LISPRD
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN2,IPLAN,IPOIN
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: CNUM_P,CNUM_F,CNUM_T,NC,
     &                                 SHR_G,BETA_PP,BETA_FF,BETA_PF,
     &                                 BRK_SH,ABKE_P0,ABKE_F0,ABKE_T0,
     &                                 ABKE_P1,ABKE_F1,ABKE_T1

      DOUBLE PRECISION :: FLOCMIC_VOL,VMU,WCHU_P,WCHU_F
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      IF(FLOC .AND. FLOC_TYPE.EQ.3 .AND. MCPBE_VER.EQ.1) THEN
!       SOURCE TERM FOR MICROFLOCS
        S0TA%ADR(IMICFLC)%P%TYPR='Q'
        S1TA%ADR(IMICFLC)%P%TYPR='Q'
        CALL OS('X=C     ',S0TA%ADR(IMICFLC)%P,C=0.D0)
        CALL OS('X=C     ',S1TA%ADR(IMICFLC)%P,C=0.D0)
!       SOURCE TERM FOR MACROFLOCS
        S0TA%ADR(IMACFLC)%P%TYPR='Q'
        S1TA%ADR(IMACFLC)%P%TYPR='Q'
        CALL OS('X=C     ',S0TA%ADR(IMACFLC)%P,C=0.D0)
        CALL OS('X=C     ',S1TA%ADR(IMACFLC)%P,C=0.D0)
!       SOURCE TERM FOR MICROFLOCS INSIDE MACROFLOCS
        S0TA%ADR(IMICF_MACF)%P%TYPR='Q'
        S1TA%ADR(IMICF_MACF)%P%TYPR='Q'
        CALL OS('X=C     ',S0TA%ADR(IMICF_MACF)%P,C=0.D0)
        CALL OS('X=C     ',S1TA%ADR(IMICF_MACF)%P,C=0.D0)
      ENDIF

!     COMPUTE FLOCCULATION KINETICS

      FLOCMIC_VOL=(1.D0/6.D0)*3.14159D0*FLOCMIC_DIAFIX**3.D0
      VMU = DNUVIV * RHO0

      DO IPLAN = 1,NPLAN
       DO IPOIN2 = 1,NPOIN2

        IPOIN=IPOIN2+(IPLAN-1)*NPOIN2

        IF(H%R(IPOIN2).LT.1.D-2) THEN
          S0TA%ADR(IMICFLC)%P%R(IPOIN)=0.D0
          S0TA%ADR(IMACFLC)%P%R(IPOIN)=0.D0
          S0TA%ADR(IMICF_MACF)%P%R(IPOIN)=0.D0
          S1TA%ADR(IMICFLC)%P%R(IPOIN)=0.D0
          S1TA%ADR(IMACFLC)%P%R(IPOIN)=0.D0
          S1TA%ADR(IMICF_MACF)%P%R(IPOIN)=0.D0
        ELSE

        CNUM_P(IPOIN) = 
     &         TA%ADR(IMICFLC)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        CNUM_F(IPOIN) = 
     &         TA%ADR(IMACFLC)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        CNUM_T(IPOIN) = 
     &      TA%ADR(IMICF_MACF)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        
        NC(IPOIN) = CNUM_T(IPOIN)/CNUM_F(IPOIN)
        IF(ISNAN(NC(IPOIN)).OR.NC(IPOIN).GT.HUGE(NC(IPOIN))) THEN
          NC(IPOIN)=NC_MAC%R(IPOIN)
        ENDIF
        NC_MAC%R(IPOIN) = MIN(MAX(NC(IPOIN),2.D0),NC1_MAX)

!       Modification for testing TCBPE kinetics only
!       SHR_G(IPOIN)=50.0D0

!       Here, Please create a depth and shear velocity dependent "SHR_G"
        SHR_G(IPOIN) = SQRT(EP%R(IPOIN)/DNUVIV)

!       FOR THE BOTTOM NODE, EP COULD ALSO USE THEORETICAL VALUE (ML)            
        IF(IPOIN.LE.NPOIN2) THEN
          SHR_G(IPOIN) = SQRT(UETCAR%R(IPOIN)**1.5/(KARMAN*0.02)
     &                       *(1-0.02/MAX(H%R(IPOIN),0.05))/DNUVIV)
        ENDIF
!       SHR_G(IPOIN) = MAX(SHR_G(IPOIN),1.D0)

        WCHU_P = WCHU%ADR(IMICFLC)%P%R(IPOIN)
        WCHU_F = WCHU%ADR(IMACFLC)%P%R(IPOIN)

        BETA_PP(IPOIN) = 2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)*4.D0
     &            +(1.D0/6.D0)*(2.D0*FLOCMIC_DIAFIX)**3.D0*SHR_G(IPOIN)

        BETA_FF(IPOIN) = 2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)*4.D0
     &      +(1.D0/6.D0)*(2.D0*FLOCMAC_DIA%R(IPOIN))**3.D0*SHR_G(IPOIN)

        BETA_PF(IPOIN) = 2.D0*KBOLZ*TEMPSTD
     &         *(1.D0/FLOCMIC_DIAFIX+1.D0/FLOCMAC_DIA%R(IPOIN))
     &         *(FLOCMIC_DIAFIX+FLOCMAC_DIA%R(IPOIN))/(3.D0*VMU)
     &         +(1.D0/6.D0)*(FLOCMIC_DIAFIX+FLOCMAC_DIA%R(IPOIN))**3.D0
     &         *SHR_G(IPOIN)+3.14159D0/4.D0
     &         *(FLOCMIC_DIAFIX+FLOCMAC_DIA%R(IPOIN))**2.D0
     &         *ABS(WCHU_P-WCHU_F)

!       Modification Proposed by Kyle Strom (2018) 
        BRK_SH(IPOIN) = BRK_EFF*SHR_G(IPOIN)*((FLOCMAC_DIA%R(IPOIN)
     &          -FLOCMIC_DIAFIX)/FLOCMIC_DIAFIX)**(3.D0-FRACDIM_MAC)
     &          *(VMU*SHR_G(IPOIN)/(BRK_FY/FLOCMAC_DIA%R(IPOIN)**2.D0))
     &          **(BRK_Q+BRK_QC*FLOCMAC_DIA%R(IPOIN)/(DNUVIV**3.D0
     &          /EP%R(IPOIN))**0.25D0)
     
! CALCULATE THE AGGREGATION AND BREAKAGE KERNELS
!       SEMI-IMPLICIT
        IF(TSS_MCPBE.EQ.1) THEN

          ABKE_P0(IPOIN) = 
     &          BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH(IPOIN)*CNUM_F(IPOIN)

          ABKE_F0(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &     *(CNUM_P(IPOIN)*CNUM_P(IPOIN))*(1.D0/(NC_MAC%R(IPOIN)-1.D0))
     &     +BRK_SH(IPOIN)*CNUM_F(IPOIN)

          ABKE_T0(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)*CNUM_P(IPOIN)
     &          *CNUM_P(IPOIN)*(NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0))
     &          +AGG_ALPHA*BETA_PF(IPOIN)*CNUM_P(IPOIN)*CNUM_F(IPOIN)

          ABKE_P1(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &          *CNUM_P(IPOIN)*(NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0))
     &          +AGG_ALPHA*BETA_PF(IPOIN)*CNUM_F(IPOIN)

          ABKE_F1(IPOIN) = 
     &           0.5D0*AGG_ALPHA*BETA_FF(IPOIN)*CNUM_F(IPOIN)

!         ABKE_T1(IPOIN) = 
!    &          BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH(IPOIN)
!    &         *TA%ADR(IMACFLC)%P%R(IPOIN)
!    &         /MAX(TA%ADR(IMICF_MACF)%P%R(IPOIN),1.D-10)

          ABKE_T1(IPOIN) = BRKFRAC_P1*BRK_SH(IPOIN)


          S0TA%ADR(IMICFLC)%P%R(IPOIN) = 
     &                           ABKE_P0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMACFLC)%P%R(IPOIN) =
     &                           ABKE_F0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMICF_MACF)%P%R(IPOIN) =
     &                           ABKE_T0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN

          S1TA%ADR(IMICFLC)%P%R(IPOIN) = 
     &                           ABKE_P1(IPOIN)
          S1TA%ADR(IMACFLC)%P%R(IPOIN) =
     &                           ABKE_F1(IPOIN)
          S1TA%ADR(IMICF_MACF)%P%R(IPOIN) =
     &                           ABKE_T1(IPOIN)

!       EXPLICIT SINK AND SOURCE TERMS
        ELSEIF(TSS_MCPBE.EQ.2) THEN

          ABKE_P0(IPOIN) =-0.5D0*AGG_ALPHA*BETA_PP(IPOIN)*CNUM_P(IPOIN)
     &          *CNUM_P(IPOIN)*(NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0))
     &          -AGG_ALPHA*BETA_PF(IPOIN)*CNUM_F(IPOIN)*CNUM_P(IPOIN)
     &          +BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH(IPOIN)*CNUM_F(IPOIN)

          ABKE_F0(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &     *(CNUM_P(IPOIN)*CNUM_P(IPOIN))*(1.D0/(NC_MAC%R(IPOIN)-1.D0))
     &     -0.5D0*AGG_ALPHA*BETA_FF(IPOIN)*CNUM_F(IPOIN)*CNUM_F(IPOIN)
     &     +BRK_SH(IPOIN)*CNUM_F(IPOIN)

          ABKE_T0(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)*CNUM_P(IPOIN)
     &          *CNUM_P(IPOIN)*(NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0))
     &          +AGG_ALPHA*BETA_PF(IPOIN)*CNUM_P(IPOIN)*CNUM_F(IPOIN)
     &          -BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH(IPOIN)*CNUM_F(IPOIN)

          S0TA%ADR(IMICFLC)%P%R(IPOIN) = 
     &                           ABKE_P0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMACFLC)%P%R(IPOIN) =
     &                           ABKE_F0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMICF_MACF)%P%R(IPOIN) =
     &                           ABKE_T0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN

          IF (ABKE_P0(IPOIN).LE.0.D0) THEN
            S0TA%ADR(IMICFLC)%P%R(IPOIN) = MAX(
     &                        ABKE_P0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                       -MAX(0.D0,TA%ADR(IMICFLC)%P%R(IPOIN))/DT)
            S0TA%ADR(IMACFLC)%P%R(IPOIN) =
     &                        ABKE_F0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
            S0TA%ADR(IMICF_MACF)%P%R(IPOIN) =
     &                        -S0TA%ADR(IMICFLC)%P%R(IPOIN)
          ELSE 
            S0TA%ADR(IMICF_MACF)%P%R(IPOIN) = MAX(
     &                     ABKE_T0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                    -MAX(0.D0,TA%ADR(IMICF_MACF)%P%R(IPOIN))/DT)
            S0TA%ADR(IMACFLC)%P%R(IPOIN) = MAX(
     &                     ABKE_F0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                    -MAX(0.D0,TA%ADR(IMACFLC)%P%R(IPOIN))/DT)
            S0TA%ADR(IMICFLC)%P%R(IPOIN) =           
     &                       -S0TA%ADR(IMICF_MACF)%P%R(IPOIN)
          ENDIF          

        ENDIF

        ENDIF

       ENDDO
      ENDDO

      IF(DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
        WRITE(LU,*) 'H',H%R(DBPOIN_MCPBE),'SHR_G',SHR_G(DBPOIN_MCPBE),
     &        'EP',EP%R(DBPOIN_MCPBE),'UETCAR',UETCAR%R(DBPOIN_MCPBE),
     &              'S0TA_MICFLC',S0TA%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &              'S0TA_MACFLC',S0TA%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &        'S0TA_MICF_MACF',S0TA%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &              'S1TA_MICFLC',S1TA%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &              'S1TA_MACFLC',S1TA%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &        'S1TA_MICF_MACF',S1TA%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &              'NC',NC_MAC%R(DBPOIN_MCPBE)
      ENDIF

      RETURN
      END