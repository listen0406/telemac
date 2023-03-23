!                    ***********************************
                     SUBROUTINE FLOC_KINETICS_3CPBE_VAR2
!                    ***********************************
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    COMPUTE FLOCCULATION KINETICS FOR MCPBE FLOCCULATION MODEL
!+               THIS SUBROUTINE IS ONLY USED FOR 3CPBE CASE.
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
     &                  FLOCMIC_DIA,FLOCMAC_DIA,FLOCMEG_DIA,RHO0,WCHU,
     &                  NPOIN2,UETCAR,H,NPLAN,NPOIN2,NC_MAC,NC_MEG,
     &                  LISPRD
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN,IPOIN2,IPLAN
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: CNUM_P,CNUM_F1,CNUM_T1,
     &                                   CNUM_F2,CNUM_T2,NC1,NC2,SHR_G
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: BETA_PP,BETA_PF1,BETA_PF2,
     &                                   BETA_F1F1,BETA_F1F2,BETA_F2F2
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: BRK_SH1,BRK_SH2
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: ABSS_P0, ABSS_P1,ABSS_F10,
     &                             ABSS_F11,ABSS_T10,ABSS_T11,ABSS_F20,
     &                             ABSS_F21,ABSS_T20,ABSS_T21
      DOUBLE PRECISION, DIMENSION(NPOIN3) :: DIN,KL_CAP,BIOGR
      DOUBLE PRECISION :: FLOCMIC_VOL,WCHU_P,WCHU_F1,WCHU_F2,VMU
!
      DOUBLE PRECISION, PARAMETER :: BIOGR_MAX =  0.D0
      DOUBLE PRECISION, PARAMETER :: OMG1      =  0.0467D0
      DOUBLE PRECISION, PARAMETER :: GAMMA_F   =  0.6D0
      DOUBLE PRECISION, PARAMETER :: DIN_HS    =  0.D0
      DOUBLE PRECISION, PARAMETER :: CPF2      =  1.D0
      DOUBLE PRECISION, PARAMETER :: CF1F2     =  1.D0
      DOUBLE PRECISION, PARAMETER :: CF2F2     =  1.D0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      IF(FLOC .AND. FLOC_TYPE.EQ.3 .AND. MCPBE_VER.EQ.3) THEN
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
!       SOURCE TERM FOR MEGAFLOCS
        S0TA%ADR(IMEGFLC)%P%TYPR='Q'
        S1TA%ADR(IMEGFLC)%P%TYPR='Q'
        CALL OS('X=C     ',S0TA%ADR(IMEGFLC)%P,C=0.D0)
        CALL OS('X=C     ',S1TA%ADR(IMEGFLC)%P,C=0.D0)
!       SOURCE TERM FOR MICROFLOCS INSIDE MACROFLOCS
        S0TA%ADR(IMICF_MACF)%P%TYPR='Q'
        S1TA%ADR(IMICF_MACF)%P%TYPR='Q'
        CALL OS('X=C     ',S0TA%ADR(IMICF_MACF)%P,C=0.D0)
        CALL OS('X=C     ',S1TA%ADR(IMICF_MACF)%P,C=0.D0)
!       SOURCE TERM FOR MICROFLOCS INSIDE MEGAFLOCS
        S0TA%ADR(IMICF_MEGF)%P%TYPR='Q'
        S1TA%ADR(IMICF_MEGF)%P%TYPR='Q'
        CALL OS('X=C     ',S0TA%ADR(IMICF_MEGF)%P,C=0.D0)
        CALL OS('X=C     ',S1TA%ADR(IMICF_MEGF)%P,C=0.D0)
!       WRITE(LU,*) 'TIME STEP IN GAIA IS ',DT
      ENDIF

!     COMPUTE FLOCCULATION KINETICS
      VMU = DNUVIV * RHO0
!
      DO IPLAN = 1,NPLAN
       DO IPOIN2 = 1,NPOIN2

        IPOIN=IPOIN2+(IPLAN-1)*NPOIN2

!       Modification for testing TCBPE kinetics only
!       SHR_G(IPOIN) = 7.31D0 !FOR VAL LEUSSEN'S SETTLING COLUMN EXPERIMENTS

!       Here, Please create a depth and shear velocity dependent "SHR_G"			 
        SHR_G(IPOIN) = SQRT(EP%R(IPOIN)/DNUVIV)
!       FOR THE BOTTOM NODE, EP COULD ALSO USE THEORETICAL VALUE (ML)            
        IF(IPOIN.LE.NPOIN2) THEN
          SHR_G(IPOIN) = SQRT(UETCAR%R(IPOIN)**1.5/(KARMAN*0.02)
     &                       *(1-0.02/MAX(H%R(IPOIN),0.05))/DNUVIV)
        ENDIF
!       SHR_G(IPOIN) = MAX(SHR_G(IPOIN),1.D0)

        IF(BIOGR_MAX .NE. 0.D0) THEN
          KL_CAP(IPOIN) = GAMMA_F*(1+OMG1)*(1.D-6/SHR_G(IPOIN))**0.5D0
     &                            /NC_MEG%R(IPOIN)**(1.D0/FRACDIM_MEG)
          DIN(IPOIN) = 2.D-3
          BIOGR(IPOIN) = BIOGR_MAX*DIN(IPOIN)/(DIN(IPOIN)+DIN_HS)
!         DT IN GAIA CAN BE DIFFERENT FROM DT_TEL IF MORFAC IS APPLIED
          FLOCMIC_DIA%R(IPOIN) = FLOCMIC_DIA%R(IPOIN)
     &                   +DT*BIOGR(IPOIN)*FLOCMIC_DIA%R(IPOIN) 
     &                   *(1.D0-FLOCMIC_DIA%R(IPOIN)/KL_CAP(IPOIN))
        ELSE
          FLOCMIC_DIA%R(IPOIN) = FLOCMIC_DIAFIX
        ENDIF

        FLOCMIC_VOL=(1.D0/6.D0)*PI*FLOCMIC_DIA%R(IPOIN)**3.D0

        CNUM_P(IPOIN) = 
     &         TA%ADR(IMICFLC)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        CNUM_F1(IPOIN) = 
     &         TA%ADR(IMACFLC)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        CNUM_T1(IPOIN) = 
     &      TA%ADR(IMICF_MACF)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        CNUM_T2(IPOIN) = 
     &      TA%ADR(IMICF_MEGF)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        
        NC1(IPOIN) =  
     &       TA%ADR(IMICF_MACF)%P%R(IPOIN)/TA%ADR(IMACFLC)%P%R(IPOIN)
        IF(ISNAN(NC1(IPOIN)).OR.NC1(IPOIN).GT.HUGE(NC1(IPOIN))) THEN
          NC1(IPOIN)=NC_MAC%R(IPOIN)
        ENDIF
        NC_MAC%R(IPOIN) = MIN(MAX(NC1(IPOIN),2.D0),NC1_MAX)

!       VARYING 3RD CLASS
        CNUM_F2(IPOIN) = 
     &            TA%ADR(IMEGFLC)%P%R(IPOIN)/(FLOCMIC_VOL*FLOCMIC_DEN)
        NC2(IPOIN) = 
     &        TA%ADR(IMICF_MEGF)%P%R(IPOIN)/TA%ADR(IMEGFLC)%P%R(IPOIN)
        IF(ISNAN(NC2(IPOIN)).OR.NC2(IPOIN).GT.HUGE(NC2(IPOIN))) THEN
          NC2(IPOIN)=NC_MEG%R(IPOIN)
        ENDIF
        NC_MEG%R(IPOIN) = 
     &              MIN(MAX(NC2(IPOIN),2.D0*NC_MAC%R(IPOIN)),NC2_MAX)

        WCHU_P  = WCHU%ADR(IMICFLC)%P%R(IPOIN)
        WCHU_F1 = WCHU%ADR(IMACFLC)%P%R(IPOIN)
        WCHU_F2 = WCHU%ADR(IMEGFLC)%P%R(IPOIN)

!       COLLISION FREQUENCY  
        BETA_PP(IPOIN) = (1.D0/6.D0)*(FLOCMIC_DIA%R(IPOIN) 
     &                  +FLOCMIC_DIA%R(IPOIN))**3.D0*SHR_G(IPOIN) ! TURBULENT SHEAR
     &                  +2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)*4.D0       ! BROWIAN MOTION
            
        BETA_PF1(IPOIN) = (1.D0/6.D0)*(FLOCMIC_DIA%R(IPOIN)
     &           +FLOCMAC_DIA%R(IPOIN))**3.D0*SHR_G(IPOIN)      ! TURBULENT SHEAR
     &           +2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)                 ! BROWIAN MOTION
     &           *(1.D0/FLOCMIC_DIA%R(IPOIN)+1.D0/FLOCMAC_DIA%R(IPOIN))
     &           *(FLOCMIC_DIA%R(IPOIN)+FLOCMAC_DIA%R(IPOIN))
     &           +PI/4.D0*(FLOCMIC_DIA%R(IPOIN)+FLOCMAC_DIA%R(IPOIN))
     &           **2.D0*ABS(WCHU_P-WCHU_F1)                     ! DIFFERENTIAL SETTLING
            
        BETA_PF2(IPOIN) = CPF2*((1.D0/6.D0)*(FLOCMIC_DIA%R(IPOIN)
     &           +FLOCMEG_DIA%R(IPOIN))**3.D0*SHR_G(IPOIN)
     &           +2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)
     &           *(1.D0/FLOCMIC_DIA%R(IPOIN)+1.D0/FLOCMEG_DIA%R(IPOIN))
     &           *(FLOCMIC_DIA%R(IPOIN)+FLOCMEG_DIA%R(IPOIN))
     &           +PI/4.D0*(FLOCMIC_DIA%R(IPOIN)+FLOCMEG_DIA%R(IPOIN))
     &           **2.D0*ABS(WCHU_P-WCHU_F2))
            
        BETA_F1F1(IPOIN) = SHR_G(IPOIN)*(1.D0/6.D0)
     &      *(FLOCMAC_DIA%R(IPOIN)+FLOCMAC_DIA%R(IPOIN))**3.D0
     &      +2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)*4.D0
            
        BETA_F1F2(IPOIN) = CF1F2*(SHR_G(IPOIN)*(1.D0/6.D0)
     &      *(FLOCMAC_DIA%R(IPOIN)+FLOCMEG_DIA%R(IPOIN))**3.D0
     &      +2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)
     &      *(1.D0/FLOCMAC_DIA%R(IPOIN)+1.D0/FLOCMEG_DIA%R(IPOIN))
     &      *(FLOCMAC_DIA%R(IPOIN)+FLOCMEG_DIA%R(IPOIN))
     &      +PI/4.D0*(FLOCMAC_DIA%R(IPOIN)+FLOCMEG_DIA%R(IPOIN))
     &      **2.D0*ABS(WCHU_F1-WCHU_F2))
            
        BETA_F2F2(IPOIN) = CF2F2*(SHR_G(IPOIN)*(1.D0/6.D0)
     &        *(FLOCMEG_DIA%R(IPOIN)+FLOCMEG_DIA%R(IPOIN))**3.D0
     &        +2.D0*KBOLZ*TEMPSTD/(3.D0*VMU)*4.D0)

!       BREAKAGE FREQUENCY
!       Modification Proposed by Kyle Strom (2018) 
        BRK_SH1(IPOIN) = BRK_EFF*SHR_G(IPOIN)*((FLOCMAC_DIA%R(IPOIN)
     &                  -FLOCMIC_DIA%R(IPOIN))/FLOCMIC_DIA%R(IPOIN))
     &                  **(3.D0-FRACDIM_MAC)*(VMU*SHR_G(IPOIN)
     &                  *FLOCMAC_DIA%R(IPOIN)**2.D0/BRK_FY)
     &                  **(BRK_Q+BRK_QC*FLOCMAC_DIA%R(IPOIN)
     &                  /(DNUVIV**3.D0/EP%R(IPOIN))**0.25D0)

        BRK_SH2(IPOIN) = BRK_EFF*SHR_G(IPOIN)*((FLOCMEG_DIA%R(IPOIN)
     &                  -FLOCMIC_DIA%R(IPOIN))/FLOCMIC_DIA%R(IPOIN))
     &                  **(3.D0-FRACDIM_MEG)*(VMU*SHR_G(IPOIN)
     &                  *FLOCMEG_DIA%R(IPOIN)**2.D0/BRK_FY)
     &                  **(BRK_Q+BRK_QC*FLOCMEG_DIA%R(IPOIN)
     &                  /(DNUVIV**3.D0/EP%R(IPOIN))**0.25D0)

!       CALCULATE THE AGGREGATION AND BREAKAGE KERNELS
!       SEMI-IMPLICIT METHOD
        IF(TSS_MCPBE.EQ.1) THEN

          ABSS_P0(IPOIN) = 
     &       BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH1(IPOIN)*CNUM_F1(IPOIN)
     &      +BRKFRAC_P2*NC_MEG%R(IPOIN)*BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

          ABSS_P1(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &      *CNUM_P(IPOIN)*(NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0))
     &      +AGG_ALPHA*BETA_PF1(IPOIN)*CNUM_F1(IPOIN)
     &      +AGG_ALPHA*BETA_PF2(IPOIN)*CNUM_F2(IPOIN)
         
          ABSS_F10(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &       *CNUM_P(IPOIN)*CNUM_P(IPOIN)/(NC_MAC%R(IPOIN)-1.D0)
     &       +(BRK_K1-1.D0)*BRK_SH1(IPOIN)*CNUM_F1(IPOIN)   
     &       +BRK_K2*BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

          ABSS_F11(IPOIN) = 0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &       *CNUM_F1(IPOIN)*(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN))
     &       /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &       +AGG_ALPHA*BETA_F1F2(IPOIN)*CNUM_F2(IPOIN)
         
          ABSS_T10(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &      *(CNUM_P(IPOIN)*CNUM_P(IPOIN))
     &      *NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0)
     &      +AGG_ALPHA*BETA_PF1(IPOIN)*CNUM_P(IPOIN)*CNUM_F1(IPOIN)
     &      +(1.D0-BRKFRAC_P2-BRKFRAC_F2)*NC_MEG%R(IPOIN)        
     &      *BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

!         ABSS_T11(IPOIN) = (0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
!    &      *CNUM_F1(IPOIN)*TA%ADR(IMACFLC)%P%R(IPOIN)
!    &      *(NC_MEG%R(IPOIN)/(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0))
!    &      +NC_MAC%R(IPOIN)*AGG_ALPHA*BETA_F1F2(IPOIN)
!    &      *TA%ADR(IMACFLC)%P%R(IPOIN)*CNUM_F2(IPOIN)
!    &      +BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH1(IPOIN)
!    &      *TA%ADR(IMACFLC)%P%R(IPOIN))
!    &      /MAX(TA%ADR(IMICF_MACF)%P%R(IPOIN),1.D-10)

          ABSS_T11(IPOIN) = (0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &      *CNUM_F1(IPOIN)/NC_MAC%R(IPOIN)
     &      *(NC_MEG%R(IPOIN)/(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0))
     &      +AGG_ALPHA*BETA_F1F2(IPOIN)*CNUM_F2(IPOIN)
     &      +BRKFRAC_P1*BRK_SH1(IPOIN))

          IF(BRK_K3.LT.1.D0) THEN 
            ABSS_F20(IPOIN) = 0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &                   *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &                   /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)

            ABSS_F21(IPOIN) = 0.5D0*AGG_ALPHA*BETA_F2F2(IPOIN)
     &                   *CNUM_F2(IPOIN)
     &                   +(1.D0-BRK_K3)*BRK_SH2(IPOIN)
          ELSE
            ABSS_F20(IPOIN) = 0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &                   *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &                   /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &                   +(BRK_K3-1.D0)*BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

            ABSS_F21(IPOIN) = 0.5D0*AGG_ALPHA*BETA_F2F2(IPOIN)
     &                   *CNUM_F2(IPOIN)
          ENDIF

          ABSS_T20(IPOIN) = AGG_ALPHA*BETA_PF2(IPOIN)
     &                 *CNUM_P(IPOIN)*CNUM_F2(IPOIN)
     &                 +0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &                 *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &                 *NC_MEG%R(IPOIN)
     &                 /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &                 +NC_MAC%R(IPOIN)*AGG_ALPHA*BETA_F1F2(IPOIN)
     &                 *CNUM_F1(IPOIN)*CNUM_F2(IPOIN)

!         ABSS_T21(IPOIN) = (1.D0-BRKFRAC_F2)*NC_MEG%R(IPOIN) !BRKFRAC_F2=0
!    &                 *BRK_SH2(IPOIN)*TA%ADR(IMEGFLC)%P%R(IPOIN)
!    &                 /MAX(TA%ADR(IMICF_MEGF)%P%R(IPOIN),1.D-10)

          ABSS_T21(IPOIN) = (1.D0-BRKFRAC_F2)*BRK_SH2(IPOIN)

          S0TA%ADR(IMICFLC)%P%R(IPOIN) = 
     &                         ABSS_P0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMACFLC)%P%R(IPOIN) = 
     &                        ABSS_F10(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMICF_MACF)%P%R(IPOIN) = 
     &                        ABSS_T10(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMEGFLC)%P%R(IPOIN) = 
     &                        ABSS_F20(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMICF_MEGF)%P%R(IPOIN) =
     &                        ABSS_T20(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN

          S1TA%ADR(IMICFLC)%P%R(IPOIN) =    ABSS_P1 (IPOIN)
          S1TA%ADR(IMACFLC)%P%R(IPOIN) =    ABSS_F11(IPOIN)
          S1TA%ADR(IMICF_MACF)%P%R(IPOIN) = ABSS_T11(IPOIN)
          S1TA%ADR(IMEGFLC)%P%R(IPOIN) =    ABSS_F21(IPOIN)
          S1TA%ADR(IMICF_MEGF)%P%R(IPOIN) = ABSS_T21(IPOIN)

        ELSEIF(TSS_MCPBE.EQ.2) THEN

          ABSS_P0(IPOIN) = -0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &      *CNUM_P(IPOIN)*CNUM_P(IPOIN)
     &      *(NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0))
     &      -AGG_ALPHA*BETA_PF1(IPOIN)*CNUM_P(IPOIN)*CNUM_F1(IPOIN)
     &      -AGG_ALPHA*BETA_PF2(IPOIN)*CNUM_P(IPOIN)*CNUM_F2(IPOIN)
     &      +BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH1(IPOIN)*CNUM_F1(IPOIN)
     &      +BRKFRAC_P2*NC_MEG%R(IPOIN)*BRK_SH2(IPOIN)*CNUM_F2(IPOIN)    
         
          ABSS_F10(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &       *CNUM_P(IPOIN)*CNUM_P(IPOIN)/(NC_MAC%R(IPOIN)-1.D0)
     &       -0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &       *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &       *(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN))
     &       /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &       -AGG_ALPHA*BETA_F1F2(IPOIN)*CNUM_F1(IPOIN)*CNUM_F2(IPOIN)
     &       +(BRK_K1-1.D0)*BRK_SH1(IPOIN)*CNUM_F1(IPOIN)   
     &       +BRK_K2*BRK_SH2(IPOIN)*CNUM_F2(IPOIN)
         
          ABSS_T10(IPOIN) = 0.5D0*AGG_ALPHA*BETA_PP(IPOIN)
     &      *(CNUM_P(IPOIN)*CNUM_P(IPOIN))
     &      *NC_MAC%R(IPOIN)/(NC_MAC%R(IPOIN)-1.D0)
     &      +AGG_ALPHA*BETA_PF1(IPOIN)*CNUM_P(IPOIN)*CNUM_F1(IPOIN)
     &      -0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &      *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &      *NC_MEG%R(IPOIN)/(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &      -NC_MAC%R(IPOIN)*AGG_ALPHA*BETA_F1F2(IPOIN)
     &      *CNUM_F1(IPOIN)*CNUM_F2(IPOIN)
     &      -BRKFRAC_P1*NC_MAC%R(IPOIN)*BRK_SH1(IPOIN)*CNUM_F1(IPOIN)
     &      +(1.D0-BRKFRAC_P2-BRKFRAC_F2)*NC_MEG%R(IPOIN)        
     &      *BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

          ABSS_F20(IPOIN) = 0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &                   *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &                   /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &                   -0.5D0*AGG_ALPHA*BETA_F2F2(IPOIN)
     &                   *CNUM_F2(IPOIN)*CNUM_F2(IPOIN)
     &                   +(BRK_K3-1.D0)*BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

          ABSS_T20(IPOIN) = AGG_ALPHA*BETA_PF2(IPOIN)
     &                 *CNUM_P(IPOIN)*CNUM_F2(IPOIN)
     &                 +0.5D0*AGG_ALPHA*BETA_F1F1(IPOIN)
     &                 *CNUM_F1(IPOIN)*CNUM_F1(IPOIN)
     &                 *NC_MEG%R(IPOIN)
     &                 /(NC_MEG%R(IPOIN)/NC_MAC%R(IPOIN)-1.D0)
     &                 +NC_MAC%R(IPOIN)*AGG_ALPHA*BETA_F1F2(IPOIN)
     &                 *CNUM_F1(IPOIN)*CNUM_F2(IPOIN)
     &                 -(1.D0-BRKFRAC_F2)*NC_MEG%R(IPOIN)
     &                 *BRK_SH2(IPOIN)*CNUM_F2(IPOIN)

          S0TA%ADR(IMICFLC)%P%R(IPOIN) = 
     &                         ABSS_P0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMACFLC)%P%R(IPOIN) = 
     &                        ABSS_F10(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMICF_MACF)%P%R(IPOIN) = 
     &                        ABSS_T10(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMEGFLC)%P%R(IPOIN) = 
     &                        ABSS_F20(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN
          S0TA%ADR(IMICF_MEGF)%P%R(IPOIN) =
     &                        ABSS_T20(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN

!         CONSERVATION OF TRACERS
          S0TA%ADR(IMICFLC)%P%R(IPOIN) = MAX(
     &                       ABSS_P0(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                      -MAX(0.D0,TA%ADR(IMICFLC)%P%R(IPOIN))/DT)
          S0TA%ADR(IMACFLC)%P%R(IPOIN) = MAX(
     &                       ABSS_F10(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                      -MAX(0.D0,TA%ADR(IMACFLC)%P%R(IPOIN))/DT)
          S0TA%ADR(IMICF_MACF)%P%R(IPOIN) = MAX(
     &                       ABSS_T10(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                   -MAX(0.D0,TA%ADR(IMICF_MACF)%P%R(IPOIN))/DT)
          S0TA%ADR(IMEGFLC)%P%R(IPOIN) = MAX(
     &                       ABSS_F20(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                      -MAX(0.D0,TA%ADR(IMEGFLC)%P%R(IPOIN))/DT)
          S0TA%ADR(IMICF_MEGF)%P%R(IPOIN) = MAX(
     &                       ABSS_T20(IPOIN)*FLOCMIC_VOL*FLOCMIC_DEN,
     &                   -MAX(0.D0,TA%ADR(IMICF_MEGF)%P%R(IPOIN))/DT)

        ENDIF

       ENDDO
      ENDDO

      IF(DBPOIN_MCPBE.GT.0.AND.MOD(LT,LISPRD).EQ.0) THEN
        WRITE(LU,*) 'H',H%R(DBPOIN_MCPBE),'SHR_G',SHR_G(DBPOIN_MCPBE),
     &        'EP',EP%R(DBPOIN_MCPBE),'UETCAR',UETCAR%R(DBPOIN_MCPBE),
     &              'S0TA_MICFLC',S0TA%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &              'S0TA_MACFLC',S0TA%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &        'S0TA_MICF_MACF',S0TA%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &              'S0TA_MEGFLC',S0TA%ADR(IMEGFLC)%P%R(DBPOIN_MCPBE),
     &        'S0TA_MICF_MEGF',S0TA%ADR(IMICF_MEGF)%P%R(DBPOIN_MCPBE),
     &              'S1TA_MICFLC',S1TA%ADR(IMICFLC)%P%R(DBPOIN_MCPBE),
     &              'S1TA_MACFLC',S1TA%ADR(IMACFLC)%P%R(DBPOIN_MCPBE),
     &        'S1TA_MICF_MACF',S1TA%ADR(IMICF_MACF)%P%R(DBPOIN_MCPBE),
     &              'S1TA_MEGFLC',S1TA%ADR(IMEGFLC)%P%R(DBPOIN_MCPBE),
     &        'S1TA_MICF_MEGF',S1TA%ADR(IMICF_MEGF)%P%R(DBPOIN_MCPBE),
     &                                'NC_MAC',NC_MAC%R(DBPOIN_MCPBE),
     &                                'NC_MEG',NC_MEG%R(DBPOIN_MCPBE)
        WRITE(LU,*) 'BETA_PF2',BETA_PF2(DBPOIN_MCPBE),
     &              'BETA_F1F1',BETA_F1F1(DBPOIN_MCPBE),
     &              'BETA_F1F2',BETA_F1F2(DBPOIN_MCPBE),
     &              'S0TA_MICF_MEGF term 1',
     &                 AGG_ALPHA*BETA_PF2(DBPOIN_MCPBE)
     &                 *CNUM_P(DBPOIN_MCPBE)*CNUM_F2(DBPOIN_MCPBE),
     &              'S0TA_MICF_MEGF term 2',
     &                  0.5D0*AGG_ALPHA*BETA_F1F1(DBPOIN_MCPBE)
     &                 *CNUM_F1(DBPOIN_MCPBE)*CNUM_F1(DBPOIN_MCPBE)
     &                 *NC_MEG%R(DBPOIN_MCPBE)/(NC_MEG%R(DBPOIN_MCPBE)
     &                 /NC_MAC%R(DBPOIN_MCPBE)-1.D0),
     &              'S0TA_MICF_MEGF term 3',
     &                  NC_MAC%R(DBPOIN_MCPBE)*AGG_ALPHA
     &                 *BETA_F1F2(DBPOIN_MCPBE)
     &                 *CNUM_F1(DBPOIN_MCPBE)*CNUM_F2(DBPOIN_MCPBE)
        WRITE(LU,*) 'BRK_SH1',BRK_SH1(DBPOIN_MCPBE),
     &              'BRK_SH2',BRK_SH2(DBPOIN_MCPBE)

      ENDIF

      RETURN
      END