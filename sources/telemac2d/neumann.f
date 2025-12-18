!> @brief    NEUMANN BOUNDARIES
!!
!!@param[in,out] UBOR  U VELOCITY AT THE BOUNDARY
!!@param[in,out] VBOR  V VELOCITY AT THE BOUNDARY
!!@param[in]     FU    FORCE IN X DIRECTION
!!@param[in]     FV    FORCE IN WHY DRIECTION
!!@param[in]     FU_IMP   IMPLICIT PART OF THE FORCE
!!@param[in]     MESH     MESH
!!@param[in]     DEDX     WATER LEVEL GRADIENT AT THE BOUNDARY
!!@param[in]     DEDXBOR  INITIAL WATER LEVEL GRADIENT AT THE BOUNDARY
!!@param[in]     NUMLIQ   V VELOCITY AT THE BOUNDARY
!!@param[in]     TETAU    IMPLICITATION COEFFCIENT
!!@param[in]     LIUBOR   BOUNDERY TYPE
!!@param[in]     FRTYPE   BOUNDERY TYPE
!!@param[in]     GRAV     ACCELERATION DUE TO GRAVITY
!!@param[in]     NGRAD_COTE  
!!@param[in]     H       WATER DEPTH
!!@param[in]     VOLU2D  VOLUME AT THE NODES
!!@param[in]     NPOIN   NUMBER OF NODES
!!@param[in]     NPTFR   NUMBER OF BOUNDARY NODES
!!@param[in]     MAXFRO  MAX NUMBER OF BOUNDARIES


      SUBROUTINE NEUMANN
     &(UBOR,VBOR,FU,FV,FU_IMP,MESH,DEDX,DEDXBOR,DT,
     & NUMLIQ,TETAU,LIUBOR,FRTYPE,GRAV,NGRAD_COTE,
     & H,VOLU2D,NPOIN,NPTFR,MAXFRO)
!     
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_SPECIAL
      

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      INTEGER, INTENT(IN) :: NPOIN,NPTFR,NGRAD_COTE,MAXFRO,
     &  FRTYPE(MAXFRO)
      DOUBLE PRECISION, INTENT(INOUT) :: UBOR(NPTFR,2),VBOR(NPTFR,2)
      DOUBLE PRECISION, INTENT(IN) :: DEDX(NPTFR*4)
      DOUBLE PRECISION,INTENT(IN) ::  FU(NPOIN),FV(NPOIN),
     & FU_IMP(NPOIN),GRAV,TETAU,DT
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      TYPE(BIEF_OBJ), INTENT(IN) :: DEDXBOR,H,VOLU2D,NUMLIQ,LIUBOR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES
      INTEGER ::  IPTFR,IFRLIQ,IPOIN
      DOUBLE PRECISION:: NX,NY,DEDKSI,DEDXTMP,DEDYTMP,FFAC,FFAC2,
     & U0, V0, N, FIMP, A, FKSI, HCOR, UPROJ
      DOUBLE PRECISION :: UTMPX,UTMPY
      DOUBLE PRECISION, PARAMETER:: HMIN = 0.1D0


!***********************************************************************

! COMPUTE NEUMANN BOUNDARIES
      IF (NGRAD_COTE.EQ.0) THEN
        RETURN
      ENDIF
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
     &      + DEDXTMP*NX + DEDYTMP*NY

          ! ROTATE BACK TO XY
          DEDXTMP    =   NX*DEDKSI
          DEDYTMP    =   NY*DEDKSI
          ! NOTE THAT FU_INP = FV_INP
          FIMP = FU_IMP(IPOIN)*A
          FFAC = (1.0D0-(1.0D0-TETAU)*FIMP*DT) /
     &           (1.0D0+TETAU*FIMP*DT)
          FFAC2 =  DT/(1.0D0+TETAU*FIMP*DT)

          !MOMENTUM BALANCE TO CALCULATE VELOCITIES
          ! (NOTE THAT GRAVITY HAS ALREADY BEEN ADDED )

          !FORCE NORMAL TO BOUNDARY
          FKSI = FU(IPOIN)* NX + FV(IPOIN)*NY

          !PROJECTED VELOCITY
          UTMPX =  FFAC *U0 + FFAC2*
     &          HCOR*(FKSI*NX + DEDXTMP)
          UTMPY =  FFAC *V0 + FFAC2*
     &          HCOR*(FKSI*NY + DEDYTMP)
          UPROJ = UTMPX*NX+UTMPY*NY

          UBOR(IPTFR,1) =  UPROJ*NX
          VBOR(IPTFR,1) =  UPROJ*NY
          UBOR(IPTFR,2) =  UPROJ*NX
          VBOR(IPTFR,2) =  UPROJ*NY

        ENDIF
      ENDDO
      
      END SUBROUTINE
!-----------------------------------------------------------------------

