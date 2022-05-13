!                    ***************************
                     SUBROUTINE NEUMANN
!                    ***************************
!
     &(UBOR,VBOR, FU,FV, FU_IMP,FV_IMP,MESH,DEDX,UTILD,VTILD)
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
     & H,ZF, VOLU2D, UNSV2D ,U, V
      USE DECLARATIONS_SPECIAL
      

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      DOUBLE PRECISION, DIMENSION(NPTFR,2) , INTENT(INOUT) :: UBOR,
     & VBOR 
      DOUBLE PRECISION, DIMENSION(NPTFR*4) , INTENT(IN) :: DEDX
      DOUBLE PRECISION, DIMENSION(NPOIN) , INTENT(IN) ::
     &  FU,FV, FU_IMP,FV_IMP, UTILD, VTILD
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES
      INTEGER ::  IPTFR, IFRLIQ, IPOIN
      DOUBLE PRECISION:: NX,NY, DEDKSI,DEDXTMP, DEDYTMP, FFAC,FFAC2,
     & U0, V0, N, DEDZETA2, FIMP, DEDZX, DEDZY,A,A2, FKSI, HCOR, UPROJ
      DOUBLE PRECISION :: UMAG, UTMP, UTMPX,UTMPY,UPARX, UPARY, TANTH
      DOUBLE PRECISION :: TMP
      DOUBLE PRECISION, SAVE :: AT = 0.0D0
      DOUBLE PRECISION  ::brol2x,brol2y
      DOUBLE PRECISION, PARAMETER:: HMIN = 0.5D0
      INTEGER, PARAMETER :: OPTIONS = 1
      DOUBLE PRECISION, PARAMETER:: R2D = 180D0/(2.0D0*ACOS(0.0D0))


!***********************************************************************

! COMPUTE NEUMANN BOUNDARIES
      
      AT = AT + DT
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
              A2 = UNSV2D%R(IPOIN)
            ! DEDX CONAINS PRESSURE IN COLUMN 3 AND 4 BUT WATER LEVELS
            ! TIMES -MINUS GRAV IN COLUMN 1 AND 2
            ! EXTRACT EXTRA GRADIENTS (DENSITY AND PRESSURE) AND ADD
              DEDXTMP = (DEDX(IPTFR+2*NPTFR)-DEDX(IPTFR))*A
              DEDYTMP = (DEDX(IPTFR+3*NPTFR)-DEDX(IPTFR+NPTFR))*A
                
            ! PARALLEL AND PERPENDICULAR TO BOUNDARY

              !X AND Y COMPONENTS PARALLEL TO BOUNDARY
              
              DEDKSI  = DEDX(IPTFR+2*NPTFR)*NX + DEDX(IPTFR+3*NPTFR)*NY
              DEDZX   = (DEDX(IPTFR+2*NPTFR)-DEDKSI*NX)*A
              DEDZY   = (DEDX(IPTFR+3*NPTFR)-DEDKSI*NY)*A
              brol2x  =  dedzx
              brol2y  =  dedzy
              DEDZX = 0.0
              DEDZY = 0.0 

              !PERPENDICULAR TO BOUNDARY FROM INPUT INCLUDING ATM
              !PRESSURE ETC         
              DEDKSI  = -GRAV*DEDXBOR%R(IPTFR)  
     &        + DEDXTMP*NX + DEDYTMP*NY  

    
            ! ROTATE BACK TO XY
              DEDXTMP    =   NX*DEDKSI + DEDZX
              DEDYTMP    =   NY*DEDKSI + DEDZY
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


           !try a sin insteand of tan.
               TANTH = (UTMPX*VTILD(IPOIN) - UTMPY*UTILD(IPOIN))/
     &           MAX(1.0D-16,SQRT((UTMPX**2 + UTMPY**2)*
     &              (VTILD(IPOIN)**2 + UTILD(IPOIN)**2)))

                TANTH = MAX(MIN(TANTH,1.0D0),-1.0D0)

              IF (OPTIONS.EQ.1) THEN
!                IF (UPROJ.LE.0.0D0) THEN
                  !INFLOW
                  UBOR(IPTFR,1) =  UTMPX-TANTH*UTMPY
                  VBOR(IPTFR,1) =  UTMPY+TANTH*UTMPX
                  UBOR(IPTFR,2) =  UTMPX
                  VBOR(IPTFR,2) =  UTMPY



              ELSE
                UTMP  = SQRT(UTMPX**2+UTMPY**2)
                UPARX  = UTILD(IPOIN)-UTMP*NX
                UPARY  = VTILD(IPOIN)-UTMP*NY
                UBOR(IPTFR,1)  = UTMP*NX+UPARX
                VBOR(IPTFR,1)  = UTMP*NY+UPARY
              ENDIF


          ENDIF
        ENDDO
      ENDIF
      
       END SUBROUTINE
!-----------------------------------------------------------------------
      
