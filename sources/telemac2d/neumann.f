!                    ***************************
                     SUBROUTINE NEUMANN
!                    ***************************
!
     &(UBOR,VBOR, FU,FV, FU_IMP,MESH,DEDX)
!
!***********************************************************************
! TELEMAC3D   V7P0                                   09/07/2014
!***********************************************************************
!
!brief    NEUMANN BOUNDARIES
!
!note    1.) 
!
!warning  
!
!history  WA BREUGEM () IMDC
!+        13/08/2015
!+        V7P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TIME          |-->| TIME
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D, ONLY: NPTFR, NPOIN, DEDXBOR, DT,
     &  NUMLIQ, TETAU, LIUBOR, FRTYPE, GRAV, NGRAD_COTE,
     & H, VOLU2D
      USE DECLARATIONS_SPECIAL
      

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      DOUBLE PRECISION, DIMENSION(NPTFR,2), INTENT(INOUT) :: UBOR, VBOR
      DOUBLE PRECISION, DIMENSION(NPTFR*4) , INTENT(IN) :: DEDX
      DOUBLE PRECISION, DIMENSION(NPOIN) , INTENT(IN) ::  FU,FV, FU_IMP
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES
      INTEGER ::  IPTFR, IFRLIQ, IPOIN
      DOUBLE PRECISION:: NX,NY, DEDKSI,DEDXTMP, DEDYTMP, FFAC,FFAC2,
     & U0, V0, N, FIMP, A, FKSI, HCOR, UPROJ
      DOUBLE PRECISION :: UTMPX,UTMPY
      DOUBLE PRECISION, PARAMETER:: HMIN = 0.1D0
      DOUBLE PRECISION, PARAMETER:: R2D = 180D0/(2.0D0*ACOS(0.0D0))


!***********************************************************************

! COMPUTE NEUMANN BOUNDARIES

      IF (NGRAD_COTE.GT.0) THEN
        DO IPTFR = 1,NPTFR
          IFRLIQ = NUMLIQ%I(IPTFR)
          IPOIN  = MESH%NBOR%I(IPTFR)
          ! SELECT NEUMANN BOUNDARY
          IF (LIUBOR%I(IPTFR).EQ.KENTU .AND. FRTYPE(IFRLIQ).EQ.3) THEN
            !CORRECT FOR DRYING FLOODING
            HCOR = MAX(MIN((H%R(IPOIN)/HMIN)**2,1.0D0),0.0D0)
            ! NORMAL VECTOR TO BOUNDARY
            NX = MESH%XNEBOR%R(IPTFR)
            NY = MESH%YNEBOR%R(IPTFR)
            N  = SQRT(NX**2+NY**2)
            NX = NX/N
            NY = NY/N
            U0 = UBOR(IPTFR,2)
            V0 = VBOR(IPTFR,2)
            A  = 1.0D0/VOLU2D%R(IPOIN)
            ! DEDX CONAINS PRESSURE IN COLUMN 3 AND 4 BUT WATER LEVELS
            ! TIMES -GRAV IN COLUMN 1 AND 2
            ! EXTRACT EXTRA GRADIENTS (DENSITY AND PRESSURE) AND ADD
            DEDXTMP = (DEDX(IPTFR+2*NPTFR)-DEDX(IPTFR))*A
            DEDYTMP = (DEDX(IPTFR+3*NPTFR)-DEDX(IPTFR+NPTFR))*A

            !PERPENDICULAR TO BOUNDARY FROM INPUT INCLUDING ATM
            !PRESSURE ETC
            DEDKSI  = -GRAV*DEDXBOR%R(IPTFR)
     &        + DEDXTMP*NX + DEDYTMP*NY

            ! ROTATE BACK TO XY
            DEDXTMP    =   NX*DEDKSI
            DEDYTMP    =   NY*DEDKSI
            ! NOTE THAT FU_INP = FV_INP
            FIMP = FU_IMP(IPOIN)*A
            FFAC = (1.0D0-(1.0D0-TETAU)*FIMP*DT) /
     &             (1.0D0+TETAU*FIMP*DT)
            FFAC2 =  DT/(1.0D0+TETAU*FIMP*DT)

            ! MOMENTUM BALANCE TO CALCULATE VELOCITIES
            ! (NOTE THAT GRAVITY HAS ALREADY BEEN ADDED )

            ! FORCE NORMAL TO BOUNDARY
            FKSI = FU(IPOIN)* NX + FV(IPOIN)*NY

           ! PROJECTED VELOCITY
            UTMPX =  FFAC *U0 + FFAC2*
     &            HCOR*(FKSI*NX + DEDXTMP)
            UTMPY =  FFAC *V0 + FFAC2*
     &            HCOR*(FKSI*NY + DEDYTMP)
            UPROJ = UTMPX*NX+UTMPY*NY

            UBOR(IPTFR,1) =  UPROJ*NX
            VBOR(IPTFR,1) =  UPROJ*NY
            UBOR(IPTFR,2) =  UPROJ*NX
            VBOR(IPTFR,2) =  UPROJ*NY

          ENDIF
        ENDDO
      ENDIF

      END SUBROUTINE
!-----------------------------------------------------------------------

