!                   ********************
                    SUBROUTINE QTRIA1IMP
!                   ********************
!
     &( F     , XK    , NF  , NDIRE , NPOIN2, TSTOT , FTOT ,FMOY, DT)
!
!***********************************************************************
! TOMAWAC   V6P1                                   27/06/2011
!***********************************************************************
!
!brief    COMPUTES THE CONTRIBUTION IMPLICITLY OF THE NON-LINEAR
!+                INTERACTIONS SOURCE TERM (FREQUENCY TRIADS).
!
!history  ABR/IMDC
!+        26/12/96
!+        V1P1
!+
!

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ALFLTA         |-->| COEFFICIENT ALPHA OF LTA TRIAD INTERACTION MODEL
!| DEPTH          |-->| WATER DEPTH
!| F              |<--| DIRECTIONAL SPECTRUM
!| FMOY           |-->| MEAN FREQUENCIES F-10
!| FREQ           |-->| DISCRETIZED FREQUENCIES
!| FTOT           |-->| SPECTRUM VARIANCE
!| GRAVIT         |-->| GRAVITY ACCELERATION
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| RFMLTA         |-->| COEFFICIENT OF LTA TRIAD INTERACTION MODEL
!| TSTOT          |<->| TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!| XK             |-->| DISCRETIZED WAVE NUMBER
!| DT             |-->| TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : GRAVIT,DEUPI, ALFLTA, RFMLTA
     &                , RAISF, FREQ, DEPTH, NDTBRK, XDTBRK
!
      USE INTERFACE_TOMAWAC, EX_QTRIA1 => QTRIA1
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)    ::  NF, NDIRE, NPOIN2
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: XK(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(IN)    :: FTOT(NPOIN2) , FMOY(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: TSTOT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: DT
!
!.....VARIABLES FROM MODULE TOMAWAC
!     """""""""""""""""""""""""""""
!| ALFLTA         |-->| COEFFICIENT ALPHA OF LTA TRIAD INTERACTION MODEL
!| RFMLTA         |-->| COEFFICIENT OF LTA TRIAD INTERACTION MODEL
!| RAISF          |-->| FREQUENTIAL RATIO
!
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER           IIND  , IFMA  , IFF   , IPL   , IPO   ,IERR,IDT
      DOUBLE PRECISION  CPH   , CGR   , BIF   , RPS2  , RP    ,
     &                  FPS2  , CPHS2 , XKPS2 , URS   , RIND  , FMAX  ,
     &                  F2P   , CPH2P , XK2P  , CGR2P , E2P   , EPS2  ,
     &                  OMP   , OM2P  , COEF  , D     , DEUKD ,
     &                  SPLUS , SMOIN ,FP    , XKP,
     &                  DTN, SOMME



      INTEGER :: NDTTRI, I, NDTMAX
      ! ADD TO .CAS FILE
      INTEGER, PARAMETER :: NDTTRI_MAX = 50
      DOUBLE PRECISION :: XDTTRI, SIMP_MAX, FAC_MAX, TMP
      ! ALFA DETRMINES THE MAXIMUM CHANGE IN THE SPECTRAL SHAPE IN A SUBSTEP
      !TODO: CALIBRATE ADD TO.CAS FILE
      DOUBLE PRECISION, PARAMETER :: ALFA = 0.2D0

      ! NEW WORK ARRAYS (TODO ADD TO POINT ETC)
      LOGICAL, SAVE :: DEJA = .FALSE.
      DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE, SAVE :: SEXP,SIMP

      XDTTRI = XDTBRK

      !ALLOCATE NEW WORK ARRAY
      IF (.NOT. DEJA) THEN
        DEJA = .TRUE.
        ALLOCATE(SEXP(NDIRE,NF),STAT = IERR)
        CALL CHECK_ALLOCATE(IERR,'QTRIA1IMP:SEXP')
        ALLOCATE(SIMP(NDIRE,NF),STAT = IERR)
        CALL CHECK_ALLOCATE(IERR,'QTRIA1IMP:SIMP')
      ENDIF
!
!.....FUNCTION / FORMULATION
!     """"""""""""""""
!
      COEF = GRAVIT*SQRT(2.D0)
!
      NDTMAX = 0
      DO IPO=1,NPOIN2
!
        D=DEPTH(IPO)
!
!.......COMPUTES THE URSELL NUMBER AT THE CONSIDERED POINT IN SPACE
!       """""""""""""""""""""""""""""""""""""""""""""""""""""
        URS = COEF*SQRT(FTOT(IPO))/(DEUPI*D*FMOY(IPO))**2
!
!.......COMPUTES THE CONTRIBUTION OF TRIADS ONLY IF URSELL > 0.1
!       """""""""""""""""""""""""""""""""""""""""
        IF (URS.GT.0.1D0) THEN
!
!.........COMPUTES THE SINE OF THE BIPHASE
!         """""""""""""""""""""""""""""
          IF (URS.GT.10.D0) THEN
            BIF=1.D0
          ELSE
            BIF=SIN(ABS(DEUPI/4.D0*(-1.D0+TANH(0.2D0/URS))))
          ENDIF
!
!.........COMPUTES THE MAXIMUM FREQUENTIAL INDEX
!         """"""""""""""""""""""""""""""""""""""
          FMAX = RFMLTA*MAX(FMOY(IPO),FREQ(1))
          RIND = 1.D0 + LOG(FMAX/FREQ(1))/LOG(RAISF)
          IFMA = MIN(INT(RIND),NF)
!
! TIME LOOP
!
          DO IDT = 1,NDTTRI_MAX
          SEXP = 0.0D0
          SIMP = 0.0D0
          DO IFF=1,IFMA
            FP  = FREQ(IFF)
            OMP = DEUPI*FP
            XKP = XK(IPO,IFF)
            CPH = OMP/XKP
!
!
!...........COMPUTES THE CONTIBUTION S+
!           """""""""""""""""""""""""""
            FPS2 = FP/2.D0
            RIND = 1.D0 + LOG(FPS2/FREQ(1))/LOG(RAISF)
            IIND = INT(RIND)
            RIND = RIND-DBLE(IIND)
!
            IF (IIND.GT.0) THEN
              DEUKD=2.D0*XKP*D
              IF(DEUKD.LE.7.D2) THEN
                CGR = CPH*(0.5D0+XKP*D/SINH(2.D0*XKP*D))
              ELSE
                CGR = 0.5D0*CPH
              ENDIF
              CALL WNSCOU(XKPS2,FPS2,D)
              CPHS2 = DEUPI*FPS2/XKPS2
!>JR @ ADJOINTWARE: ALGORITHMIC DIFFERENTIATION
              RPS2 = CPH*CGR*(
     &               XKPS2**2*(GRAVIT*D+2.D0*CPHS2**2)/(XKP*D)/
     &   (GRAVIT*D+(2.D0/15.D0)*GRAVIT*D**3*XKP**2-0.4D0*(OMP*D)**2)
     &               )**2
!              RPS2 = CPH*CGR*RPP(XKPS2,CPHS2,XKP,OMP,D)**2
!<JR @ ADJOINTWARE
!
              DO IPL=1,NDIRE
                EPS2=(1.D0-RIND)*F(IPO,IPL,IIND)+RIND*F(IPO,IPL,IIND+1)
                SPLUS = ALFLTA*RPS2*BIF*EPS2
                IF(EPS2.GT.2.0D0*F(IPO,IPL,IFF)) THEN
                    SEXP(IPL,IFF) = SPLUS*EPS2
                    SIMP(IPL,IFF) = -2.0D0*SPLUS
                ENDIF
              ENDDO
            ENDIF
!
!
!...........COMPUTES THE CONTIBUTION S-
!           """""""""""""""""""""""""""
            F2P = 2.D0*FP
            RIND = 1.D0 + LOG(F2P/FREQ(1))/LOG(RAISF)
            IIND = INT(RIND)
            RIND = RIND-DBLE(IIND)
            IF (IIND.LT.IFMA) THEN
              OM2P  = DEUPI*F2P
              CALL WNSCOU(XK2P,F2P,D)
              CPH2P = OM2P/XK2P
              DEUKD=2.D0*XK2P*D
              IF(DEUKD.LE.700D2) THEN
                CGR2P = CPH2P*(0.5D0+XK2P*D/SINH(2.D0*XK2P*D))
              ELSE
                CGR2P = CPH2P*0.5D0
              ENDIF
!>JR @ ADJOINTWARE: ALGORITHMIC DIFFERENTIATION
              RP    = CPH2P*CGR2P*(
     &                XKP**2*(GRAVIT*D+2.D0*CPH**2)/(XK2P*D)/
     &   (GRAVIT*D+(2.D0/15.D0)*GRAVIT*D**3*XK2P**2-0.4D0*(OM2P*D)**2)
     &                )**2
!              RP    = CPH2P*CGR2P*RPP(XKP,CPH,XK2P,OM2P,D)**2
!<JR @ ADJOINTWARE
!
! NOTE: FURTHER OPTIMISATION POSSIBLE BY STORING COFFIECINTS AND REUSING EVERY TIME STEP
              DO IPL=1,NDIRE
                E2P = (1.D0-RIND)*F(IPO,IPL,IIND)+RIND*F(IPO,IPL,IIND+1)
                SMOIN = 2.D0*ALFLTA*RP*BIF*(F(IPO,IPL,IFF)-2.D0*E2P)
                IF (F(IPO,IPL,IFF).GT.2.D0*E2P) THEN
                     SIMP(IPL,IFF)  = SIMP(IPL,IFF) - SMOIN
                ENDIF
              ENDDO
            ENDIF
          ENDDO !IFF

          !DETERMINE OPTIMUM TIME STEP AT THE FRIST CALCUALTIOM
          IF (IDT.EQ.1) THEN
            ! THIS MUST BE MIIMUM, BECAUE SIMP IS NEGATIVE
            SIMP_MAX = -MINVAL(SIMP)
            FAC_MAX  = SIMP_MAX*ALFA/(DT*(1.0D0-ALFA))
            NDTTRI = NDTTRI_MAX
            DO I = 1,NDTTRI_MAX
               TMP = (XDTTRI-1.0D0)/(XDTTRI**I-1.0D0)
               IF (TMP.LT.FAC_MAX) THEN
                  NDTTRI = I
                  EXIT
               ENDIF
            ENDDO
            NDTMAX = MAX(NDTMAX,NDTTRI)
            SOMME=(XDTTRI**NDTTRI-1.D0)/(XDTTRI-1.D0)
            DTN=DT/SOMME
          ENDIF


            !UPDATE F
         ! THE SCHEME MAKES SURE THAT NEGATIVE ENERGY CANNOT HAPPEN
         ! SO NO MAX STATEMENT IS NEEDED
         ! THE SCHEME IS SLIGHLY MORE ROBUST THAN THE DEFAULT ONE, SUCH THAT LESS BREAKING TIME STEPS ARE NEEDED
         ! IT IS NEEDED THOUGH TO INCREASE THE COEFFICIENT OF THE TIME SUB-INCREMENTS FOR BREAKING E.G. TO 2.0
         ! IT SEEMS NECESSARY TO HAVE EITHER AUTOMATIC DETERMINATION OF THE TIME STEP
         !


          DO IFF=1,IFMA
            DO IPL=1,NDIRE
               IF (SIMP(IPL,IFF).GE.0.0D0) THEN
                   !EXPLICIT
                  F(IPO,IPL,IFF) = F(IPO,IPL,IFF)*
     &              (1.0D0+DTN*SIMP(IPL,IFF)) +  DTN*SEXP(IPL,IFF)
               ELSE
                  !IMPLICIT
                  F(IPO,IPL,IFF) =(F(IPO,IPL,IFF) + DTN*SEXP(IPL,IFF))/
     &                              (1.0D0-DTN*SIMP(IPL,IFF))
               ENDIF
            ENDDO
          ENDDO !IFF

          !UPDATE TIME STEP
          DTN=DTN*XDTTRI

          !EXIT LOOP IF NEEDED
          IF (IDT.EQ.NDTTRI) THEN
             EXIT
          ENDIF
          ENDDO !IDT

        ENDIF  !URS .GT.0.1
      ENDDO   !IPO
      WRITE (LU,*) 'MAXIMUM ITERATIONS OFR TRIADS ', NDTMAX
!
      RETURN
      END
