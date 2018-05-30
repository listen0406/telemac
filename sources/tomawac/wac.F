!                    **************
                     SUBROUTINE WAC
!                    **************
!
     &(PART, CODE, NIT_ORI)
!
!***********************************************************************
! TOMAWAC   V7P3
!***********************************************************************
!
!brief    MAIN SUBROUTINE OF TOMAWAC
!+               SOLVES THE EQUATION FOR THE
!+               DIRECTIONAL WAVE SPECTRUM
!
!history  J-M HERVOUET (EDF - LNHE)
!+        29/01/2013
!+        V6P3
!+   Radiation stresses for Telemac now computed independently of the
!+   printouts on results file.
!+   Call to tomawac_constants moved to lecdon_tomawac.
!
!history  J-M HERVOUET (EDF - LNHE)
!+        22/03/2013
!+        V6P3
!+   New arguments DIRMOY_TEL,HM0_TEL, TPR5_TEL for transmission to
!+   Sisyphe through Telemac-2D or 3D. Values computed in case of triple
!+   coupling.
!
!history  E. GAGNAIRE-RENOU (EDF - LNHE)
!+        12/09/2014
!+        V7P0
!+   New arguments for SEMIMP for wave-blocking effects
!+   Call the new routine LIMITE
!
!history  J-M HERVOUET (EDF - LNHE)
!+        15/09/2014
!+        V7P0
!+   Initialisation of SUSOLD and STRA34 if .NOT.VENT
!+   (a former overlooked bug)
!+   PERCOU_WAC now used (correction by Catherine Villaret (HR+EDF)
!+   and Pablo*(Tassi+Santoro)).
!
!history  C VILLARET (HRW+EDF) & J-M HERVOUET (EDF - LNHE)
!+        18/09/2014
!+        V7P0
!+   Adding the variable ORBVEL_TEL in argument (orbital velocity)
!+   for sending it back to the calling program.
!
!history Y AUDOUIN (LNHE)
!+       25/05/2015
!+       V7P0
!+       Modification to comply with the hermes module
!
!history A JOLY (LNHE)
!+       18/05/2017
!+       V7P3
!+       Possibility to read a text file with coordinates of the nodes
!+       for which a spectra will be written.
!
!history A JOLY (LNHE)
!+       18/05/2017
!+       V7P3
!+       Moved LIMWAC to the end of the time stepping operations to
!+       better impose dirac boundary conditions.
!
!history A JOLY (EDF-LNHE)
!+       18/05/2017
!+       V7P3
!+       In semimp, new condition to stop source terms being added to
!+       open boundaries.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CODE           |-->| CALLING PROGRAM (IF COUPLING)
!| PART           |-->| -1: NO COUPLING
!|                |   |  0: COUPLING WITH TELEMAC (INITIALISATION)
!|                |   |  1: COUPLING WITH TELEMAC (LOOP OVER TIME STEPS)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TOMAWAC
      USE INTERFACE_TOMAWAC, EX_WAC => WAC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,           INTENT(IN)      :: PART
      CHARACTER(LEN=24), INTENT(IN)      :: CODE
      INTEGER,           INTENT(IN),OPTIONAL :: NIT_ORI
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION DT_MIN,DT_MAX
      INTEGER          DUMMY,LT_WAC, IREC
!
      INTEGER LT1
      INTEGER DATE(3),TIME(3),IP
!
!     TV1 Time for wind 1
!     TV2 Time for wind 2
!
      DOUBLE PRECISION TV1,TV2,TC1,TC2,TM1,TM2
      INTEGER ADC,MDC,JDC,HDC,NVHMA,NVCOU,NVWIN,NBD
      LOGICAL IMPRES, DEBRES
      INTEGER TOTAL_ITER

!-----------------------------------------------------------------------
!
      IF(PART.EQ.WAC_FULL_RUN.OR.
     &   PART.EQ.WAC_CPL_INIT.OR.
     &   PART.EQ.WAC_CPL_RUN.OR.
     &   PART.EQ.WAC_API_INIT) THEN
#if defined COMPAD
      CALL AD_TOMAWAC_BEGIN
      CALL AD_TOMAWAC_INITIALISATION_BEGIN
#endif
!
!-----------------------------------------------------------------------
!
!     QINDI_WAC ALLOCATED ONLY AT FIRST CALL
!
      IF(.NOT.DEJA_WAC) THEN
        ALLOCATE(QINDI_WAC(NPLAN))
        DEJA_WAC=.TRUE.
      ENDIF
!
!=====C
!  1  C INITIALISATIONS DES VARIABLES LOCALES
!=====C======================================
!COUPLAGE : verification des conditions pour le couplage
!           TELEMAC-TOMAWAC
!
      IF(DEBUG.GT.0) THEN
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) 'ENTREE DANS TOMAWAC, AVEC AT_TEL=',
     &      CPL_WAC_DATA%AT_TEL,
     &      'NIT_TEL',CPL_WAC_DATA%NIT_TEL,'DONTEL',DONTEL
        ELSE
          WRITE(LU,*) 'ENTERING TOMAWAC, WITH T_TEL=',
     &      CPL_WAC_DATA%AT_TEL,
     &      'NIT_TEL',CPL_WAC_DATA%NIT_TEL,'DONTEL',DONTEL
        ENDIF
      ENDIF
      IF(PART.EQ.WAC_CPL_INIT.OR.PART.EQ.WAC_CPL_RUN) THEN
        IF(MAREE.OR.COUSTA.OR.DONTEL) THEN
           IF(LNG.EQ.1) THEN
             WRITE(LU,*) ''
             WRITE(LU,*) '***************************************'
             WRITE(LU,*) ' ATTENTION : COUPLAGE TELEMAC-TOMAWAC :'
             WRITE(LU,*) ' AUCUN FICHIER DE COURANT/MAREE NE DOIT'
             WRITE(LU,*) ' ETRE UTILISE EN ENTREE.               '
             WRITE(LU,*) '           ARRET DU PROGRAMME          '
             WRITE(LU,*) '***************************************'
           ELSE
             WRITE(LU,*) ''
             WRITE(LU,*) '***************************************'
             WRITE(LU,*) ' ATTENTION : COUPLING TELEMAC-TOMAWAC :'
             WRITE(LU,*) ' CURRENT/WATER LEVEL FILE CANNOT BE    '
             WRITE(LU,*) ' USED AS INPUT FILE.                   '
             WRITE(LU,*) '         END OF THE COMPUTATION        '
             WRITE(LU,*) '***************************************'
           ENDIF
           CALL PLANTE(1)
           STOP
        ENDIF
! CV (taken by JMH on 15/09/2014)
!       DT_MAX=MAX(DT,CPL_WAC_DATA%DT_TEL)
!       DT_MIN=MIN(DT,CPL_WAC_DATA%DT_TEL)
!       Changed to
        DT_MAX=MAX(DT,CPL_WAC_DATA%DT_TEL*CPL_WAC_DATA%PERCOU_WAC)
        DT_MIN=MIN(DT,CPL_WAC_DATA%DT_TEL*CPL_WAC_DATA%PERCOU_WAC)
! CV
        IF(ABS(NINT(DT_MAX/DT_MIN)-DT_MAX/DT_MIN).GT.1.D-6) THEN
          IF(LNG.EQ.1) THEN
            WRITE(LU,*) ''
            WRITE(LU,*) '***************************************'
            WRITE(LU,*) ' ATTENTION : COUPLAGE TELEMAC-TOMAWAC :'
            WRITE(LU,*) ' LES DEUX PAS DE TEMPS UTILISES NE SONT'
            WRITE(LU,*) ' PAS UN MULTIPLE DE L''AUTRE.          '
            WRITE(LU,*) '           ARRET DU PROGRAMME          '
            WRITE(LU,*) '***************************************'
          ELSEIF(LNG.EQ.2) THEN
            WRITE(LU,*) ''
            WRITE(LU,*) '***************************************'
            WRITE(LU,*) ' ATTENTION : COUPLING TELEMAC-TOMAWAC :'
            WRITE(LU,*) ' THE CHOSEN TIME STEPS ARE NOT MULTIPLE'
            WRITE(LU,*) ' OF EACH OTHER.                        '
            WRITE(LU,*) '         END OF THE COMPUTATION        '
            WRITE(LU,*) '***************************************'
          ENDIF
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDIF
!
!.....1.4 INITIALISATION DES TABLEAUX DATE ET TIME
!
      ADC=INT(DDC*1.D-8)
      MDC=INT(DDC*1.D-6)
      JDC=INT(DDC*1.D-4)
      HDC=INT(DDC*1.D-2)
      DATE(1)=ADC
      DATE(2)=MDC-100*ADC
      DATE(3)=JDC-100*MDC
      TIME(1)=HDC-100*JDC
      TIME(2)=INT(DDC-100.D0*HDC)
      TIME(3)=0
!
!.....1.5 READ ASCII FILES WITH COORDINATES OF POINTS FOR WHICH
!         SPECTRA WILL NEED TO BE READ
!
      IF((WAC_FILES(LEOWXY)%NAME(1:1).NE.' ').AND.
     &   (PART.EQ.WAC_FULL_RUN.OR.PART.EQ.WAC_CPL_INIT.OR.
     &     PART.EQ.WAC_API_INIT.OR.PART.EQ.WAC_API_RUN))THEN
        IF(DEBUG.GT.0)
     &  WRITE(LU,*)'CALLING READ_SPECTRA_COORDS FOR PRINTOUT'
        CALL READ_SPECTRA_COORDS(WAC_FILES(LEOWXY)%LU,
     &                           NPLEO,XLEO,YLEO)
        IF(DEBUG.GT.0)WRITE(LU,*)'BACK FROM  READ_SPECTRA_COORDS'
        ! ALLOCATE THE MEMORY FOR THE NODE NUMBERS OF THE SPECTRA
        IF(ALLOCATED(NOLEO))DEALLOCATE(NOLEO)
        ALLOCATE(NOLEO(NPLEO))
      ENDIF
!
!.....1.5 READ ASCII FILES WITH COORDINATES OF POINTS FOR WHICH
!         SPECTRA WILL NEED TO BE READ
!
      IF((WAC_FILES(LEOIXY)%NAME(1:1).NE.' ').AND.
     &   (PART.EQ.WAC_FULL_RUN.OR.PART.EQ.WAC_CPL_INIT.OR.
     &     PART.EQ.WAC_API_INIT.OR.PART.EQ.WAC_API_RUN))THEN
        IF(DEBUG.GT.0)
     &  WRITE(LU,*)'CALLING READ_SPECTRA_COORDS FOR IMPOSED SPECTRA'
        CALL READ_SPECTRA_COORDS(WAC_FILES(LEOIXY)%LU,
     &                           NPSPE,XSPE,YSPE)
        IF(DEBUG.GT.0)WRITE(LU,*)'BACK FROM  READ_SPECTRA_COORDS'
      ENDIF
!
!
!=====C
!  2  C LECTURE DES CONDITIONS LIMITES ET INDICES DES POINTS FRONTIERES
!=====C================================================================
!
!COUPLAGE TELEMAC-TOMAWAC : initialisation
!
      IF(PART.EQ.WAC_FULL_RUN.OR.PART.EQ.WAC_CPL_INIT.OR.
     &   PART.EQ.WAC_API_INIT) THEN
        CALL WAC_INIT (
     &    PART,TV1,TV2,TC1,TC2,TM1,TM2,NVHMA,
     &    NVCOU,NVWIN,NBD,IMPRES,DEBRES,DATE,TIME)
      ENDIF
      ENDIF ! PART.LE.2
!
!COUPLAGE TELEMAC-TOMAWAC
      IF(PART.NE.WAC_CPL_INIT) THEN
!
!Preparation au couplage : on calcule le nombre de cycle
! de la boucle en temps, selon la duree du pas de temps dans
! Telemac (CPL_WAC_DATA%DT_TEL) et dans Tomawac (DT).
! On assigne a DUMMY la valeur originaire du nombre de pas
! de temps specifie dans le fichier .cas de Tomawac.
!
      IF(PART.EQ.WAC_CPL_RUN) THEN
        AT=CPL_WAC_DATA%AT_TEL
        DUMMY=NIT
!       IF(DT.GE.CPL_WAC_DATA%DT_TEL) NIT=1
!       IF(DT.LT.CPL_WAC_DATA%DT_TEL) NIT=NINT(CPL_WAC_DATA%DT_TEL/DT)
        IF(DT.GT.CPL_WAC_DATA%DT_TEL*CPL_WAC_DATA%PERCOU_WAC) THEN
          IF(LNG.EQ.1) THEN
            WRITE(LU,*) ''
            WRITE(LU,*) '***************************************'
            WRITE(LU,*) ' ATTENTION : COUPLAGE TELEMAC-TOMAWAC :'
            WRITE(LU,*) '                                       '
            WRITE(LU,*) '                                       '
            WRITE(LU,*) '           ARRET DU PROGRAMME          '
            WRITE(LU,*) '***************************************'
          ELSE
            WRITE(LU,*) ''
            WRITE(LU,*) '***************************************'
            WRITE(LU,*) ' ATTENTION : COUPLING TELEMAC-TOMAWAC :'
            WRITE(LU,*) ' TOMAWAC TIME STEP CAN NOT BE GREATER  '
            WRITE(LU,*) ' THAN TELEMAC TIME STEP                '
            WRITE(LU,*) '         END OF THE COMPUTATION        '
            WRITE(LU,*) '***************************************'
          ENDIF
          CALL PLANTE(1)
          STOP
        ENDIF
        IF(DT.LE.CPL_WAC_DATA%DT_TEL*CPL_WAC_DATA%PERCOU_WAC) THEN
          NIT = NINT(CPL_WAC_DATA%DT_TEL*CPL_WAC_DATA%PERCOU_WAC/DT)
        ENDIF
      ENDIF
!Fin COUPLAGE
!
!COUPLAGE TELEMAC-TOMAWAC : LT est defini comme le numero de pas
!         de temps effectifs de TOMAWAC. La variable LT_WAC
!         compte les pas de temps de chaque boucle, meme
!         quand TOMAWAC est appele par TELEMAC
!
!=====C
!  11 C BOUCLE EN TEMPS PRINCIPALE.
!=====C============================
!
      DO LT_WAC=1,NIT
!
!------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TOMAWAC_TIMESTEP_BEGIN
#endif
!
!------------------------------------------------------------------
!
!.....11.1 AFFECTATION DE LA DATE DE FIN DU PAS DE TEMPS COURANT.
!
      AT=AT+DT
!Calcul de LT (NOTE JMH: WHY NOT LT=LT+1 ?)
      LT=NINT((AT-AT0)/DT)
!
!Fin COUPLAGE
!
      CALL IMPR(LISPRD,LT,AT,LT,3)
!
!     11.2 AFFECTATION DES CONDITIONS AUX LIMITES.
!
      IF (AVANT) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE LIMWAC'
        CALL LIMWAC
     &(F,      FBOR,   LIFBOR, NPTFR, NPLAN,  NF,     TETA, FREQ,
     & NPOIN2, NBOR,   AT, LT, DDC,   LIMSPE, FPMAXL, FETCHL , SIGMAL,
     & SIGMBL, GAMMAL, FPICL,  HM0L,  APHILL, TETA1L, SPRE1L,
     & TETA2L, SPRE2L, XLAMDL, X, Y,  KENT,   KSORT,
     & WAC_FILES(WACFO1)%LU, WAC_FILES(WACBI1)%LU,WAC_FILES(WACBI1)%FMT,
     & UV,     VV,     SPEULI, VENT,  VENSTA, GRAVIT, PRIVE,
     & NPRIV,  SPEC,   FRA,    DEPTH, FRABL,  BOUNDARY_COLOUR%I,
     & WAC_FILES(IMPSPE))
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE LIMWAC'
      ENDIF
!
!     11.2 MISE A ZERO DU SPECTRE SUR LES POINTS OU PROF < PROMIN
!     I GUESS I DO NOT HAVE THOSE ANYMORE....SINCE I CHANGED DEPTH
      IF (.NOT.PROINF) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE ECRETE'
        IF (ECRET) CALL ECRETE(SF%R,SDEPTH%R,NPOIN2,NPLAN,NF,PROMIN)
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE ECRETE'
      ENDIF
!LT1=MAX((LT/LAM)*LAM,2) : DO NOT SEE WHY STARTING AT 2 ...
      IF (MAREE.OR.COURAN) LT1=1+(LT/LAM)*LAM
c$$$      IF(MAREE) THEN
c$$$!       JMH 08/02/20013 : THIS WAS DONE TO ADD AFTER THE
c$$$!       ELEVATION READ IN CORMAR. NOW WE READ DIRECTLY THE DEPTH
c$$$!     SO THIS IS PROBABLY USELESS.
c$$$        IF(LT.EQ.LT1) THEN
c$$$          DO IP=1,NPOIN2
c$$$            DEPTH(IP)=ZREPOS-ZF(IP)
c$$$          ENDDO
c$$$        ENDIF
c$$$      ENDIF
!
!......11.3 UPDATING DEPTH AND CURRENTS
!
!     COUPLING TELEMAC-TOMAWAC OR CURRENTS AND/OR DEPTH IN A FILE
!     THEY ARE UPDATED HERE.
!
      IF(MAREE.AND.LT.EQ.LT1.OR.
     &   (PART.EQ.WAC_CPL_RUN.AND.LT_WAC.EQ.1)) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE CORMAR'
        CALL CORMAR(AT,LT,TC1,TC2,TM1,TM2,
     &              NVHMA,NVCOU,PART,CPL_WAC_DATA%U_TEL,
     &              CPL_WAC_DATA%V_TEL,CPL_WAC_DATA%H_TEL)
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE CORMAR'
        IF(THRESHOLD) THEN
          DO IP=1,NPOIN2
            IF(DEPTH(IP).LT.PROMIN) DEPTH(IP)=0.9D0*PROMIN
          ENDDO
          ELSE
          DO IP=1,NPOIN2
            IF(DEPTH(IP).LT.PROMIN) DEPTH(IP)=PROMIN
          ENDDO
        ENDIF
!
!......11.3.1 PREPARING PROPAGATION (METHOD OF CHARACTERISTICS).
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE INIPHY'
        CALL INIPHY(XK, CG, B, DEPTH, FREQ,
     &              COSF, NPOIN2, NF, PROINF, SPHE)
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE INIPHY'
!
        IF(PROP) THEN
!
          CALL IMPR(LISPRD,LT,AT,LT,1)
          CALL IMPR(LISPRD,LT,AT,LT,2)
          IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE PREPRO 2'
!
          CALL PREPRO
!        EX-SCX      EX-SCY (MEMORY OPTIMISATION)
     & ( STSDER, STSTOT, SCT,   SCF,  DT,     STETA,
     &   COSTET, SINTET, SFR,    IKLE2, IBOR, TRA01, SSHP1,
     &   SSHZ,   SSHF,   ELT,    ETA,   FRE,  DEPTH, DZHDT,
     &   DZX,    DZY,    UC,     VC,    DUX,  DUY,   DVX,
     &   DVY,    XK,     CG,     COSF,  TGF,  ITR01, NPOIN3,
     &   NPOIN2, NELEM2, NPLAN,  NF,    COURAN.OR.PART.EQ.WAC_CPL_RUN,
     &   SPHE,   PROINF, PROMIN, MESH,  MESH3D, MESH%IKLE,
     &   TB,     IELM3,  SISUB )
!Fin COUPLAGE
          IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE PREPRO 2'
        ENDIF
      ENDIF
!Fin cycle IF((MAREE.AND.LT.EQ.LT1).OR.
!             (PART.EQ.WAC_CPL_RUN.AND.LT_WAC.EQ.1))
!------------------------------------------------------------------
!V6P2 Diffraction : diffraction term calculation
      IF(DIFFRA.GT.0) THEN
        IF(LT.EQ.NPTDIF)THEN
          WRITE(LU,*)'*********************************'
          WRITE(LU,*)'DIFFRACTION IS TAKEN INTO ACCOUNT'
          WRITE(LU,*)'*********************************'
        ENDIF
        IF(LT.GE.NPTDIF) THEN
          IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE PREDIF'
          CALL PREDIF
!        EX-SCX%R     EX-SCY%R (MEMORY OPTIMISATION)
     & ( STSDER, STSTOT, SCT,    DT,    STETA, COSTET, SINTET,
     &   FREQ,   IKLE2,  IBOR,   TRA01, SSHP1, SSHZ,   ELT,
     &   ETA,    DEPTH,  DZX,    DZY,   XK,    CG,     ITR01,
     &   NPOIN3, NPOIN2, NELEM2, NPLAN, NF,
     &   COURAN.OR.PART.EQ.WAC_CPL_RUN,
     &   SPHE,   PROINF, A,      DFREQ, F,     CCG,    DIV, DELTA,
     &   DDX,    DDY,    F2DIFM, NBOR,  NPTFR, XKONPT, RX,
     &   RY,     RXX,    RYY,    NEIGB, NB_CLOSE,DIFFRA,MAXNSP,
     &   FLTDIF, MESH3D, MESH,   IELM3, TB,    ISUB,   MESH%IKLE)
          IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE PREDIF'
        ENDIF
      ENDIF
!V6P2 End diffraction
!-------------------------------------------------------------------
!
!.....11.3 PROPAGATION (INTERPOLATION AU PIED DES CARACTERISTIQUES).
!
      IF(PROP) THEN
        CALL IMPR(LISPRD,LT,AT,LT,5)
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE PROPA',LT
        CALL PROPA(F, B,      SSHP1, SSHZ, SSHF, ELT, ETA, FRE,
     &      IKLE_EXT, NPOIN3, NPOIN2,NPLAN,NF,
     &      COURAN.OR.PART.EQ.WAC_CPL_RUN,
!                                               WORK ARRAYS HERE
     &      TSDER,    STSTOT, ITR01, T3_01,T3_02,ISUB, MESH3D)
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE PROPA'
      ENDIF
!
!.....11.4 ECRETE PAR RAPPORT A UN SPECTRE LIMITE APRES PROPAGATION.
!
      IF(SDSCU.EQ.1) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE LIMITE'
        CALL LIMITE(F, FREQ, NPOIN2, NPLAN, NF)
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE LIMITE'
      ELSEIF(SDSCU.GT.2) THEN
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) ''
          WRITE(LU,*) '*************************'
          WRITE(LU,*) '  OPTION POUR LES FORTS  '
          WRITE(LU,*) '    COURANTS INCONNUE    '
          WRITE(LU,*) '*************************'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) ''
          WRITE(LU,*) '**************************'
          WRITE(LU,*) '   UNKNOWN OPTION FOR     '
          WRITE(LU,*) '    STRONG CURRENTS       '
          WRITE(LU,*) '**************************'
        ENDIF
        CALL PLANTE(1)
        STOP
      ELSEIF(SDSCU.EQ.2.AND..NOT.TSOU) THEN
        IF(LNG.EQ.1) THEN
          WRITE(LU,*) ''
          WRITE(LU,*) '****************************'
          WRITE(LU,*) ' PRISE EN COMPTE DES TERMES '
          WRITE(LU,*) '  SOURCES OBLIGATOIRE POUR  '
          WRITE(LU,*) '   OPTION 2 POUR LES FORTS  '
          WRITE(LU,*) '         COURANTS           '
          WRITE(LU,*) '****************************'
        ELSEIF(LNG.EQ.2) THEN
          WRITE(LU,*) ''
          WRITE(LU,*) '****************************'
          WRITE(LU,*) '  CONSIDERATION OF SOURCE   '
          WRITE(LU,*) '   TERMS MANDATORY FOR      '
          WRITE(LU,*) '    OPTION 2 FOR STRONG     '
          WRITE(LU,*) '         CURRENTS           '
          WRITE(LU,*) '****************************'
        ENDIF
        CALL PLANTE(1)
        STOP
      ENDIF
!
!.....11.5 INTEGRATION DES TERMES SOURCES.
!
      IF(TSOU) THEN
        CALL IMPR(LISPRD,LT,AT,NSITS,4)
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE SEMIMP'
        CALL SEMIMP(F,  CF, XK, FREQ, DFREQ, DEPTH, UV, VV,
     &  X,      Y,    WAC_FILES(WACVEB)%LU, WAC_FILES(WACVEF)%LU,
     &  NBOR,   NPTFR,  DDC,    TV1,   TV2,   UV1,    VV1,    UV2,  VV2,
     &  TETA,   SINTET, COSTET, INDIV,  TAILF,RAISF,  GRAVIT, CFROT1,
     &  CMOUT1, CMOUT2, CMOUT3, CMOUT4,CMOUT5,CMOUT6, AT,     DTSI,
     &  ROAIR,  ROEAU,  XKAPPA, BETAM, DECAL, CDRAG,  ALPHA,  ZVENT,
     &  NF,     NPLAN,  NPOIN2, IANGNL,COEFNL,F1,     NSITS,  SMOUT,
     &  SFROT,  SVENT,  LVENT,  STRIF, VENT,  VENSTA, VX_CTE, VY_CTE,
     &  SBREK,  ALFABJ, GAMBJ1, GAMBJ2,IQBBJ, IHMBJ,  IFRBJ,  BORETG,
     &  GAMATG, IWHTG,  IFRTG,  ALFARO,GAMARO,GAM2RO, IDISRO, IEXPRO,
     &  IFRRO,  BETAIH, EM2SIH, IFRIH, COEFHS,XDTBRK, NDTBRK, STRIA,
     &  ALFLTA, RFMLTA, KSPB,   BDISPB,BDSSPB,PROINF, DF_LIM, LIMIT,
     &  CIMPLI, COEFWD, COEFWE, COEFWF,COEFWH,WAC_FILES(WACVEB)%NAME,
     &  WAC_FILES(WACVEB)%FMT,  WAC_FILES(WACVEF)%NAME,
     &  WAC_FILES(WACVEF)%FMT,  NBD,   QINDI_WAC,     TAUWAV,  USOLD,
     &  TWOLD,  Z0OLD,  TSTOT,  TSDER, TOLD,  TNEW,   TRA31,  TRA32,
     &  TRA33,  TRA34,  TRA35,  TRA36, TRA37, TRA38,  TRA39,  T1,
     &  T2,     T3,     T4,     BETA,  NQ_OM2,NF1,    NF2,    NT1,
     &  NCONF,  NCONFM, SEUIL,  LBUF,  DIMBUF,F_POIN, T_POIN, F_COEF,
     &  F_PROJ, TB_SCA, K_IF1,  K_1P,  K_1M,  K_IF2,  K_IF3,  K_1P2P,
     &  K_1P2M, K_1P3P, K_1P3M, K_1M2P,K_1M2M,K_1M3P, K_1M3M, IDCONF,
     &  TB_V14, TB_V24, TB_V34, TB_TPM,TB_TMP,TB_FAC, MDIA,   IANMDI,
     &  COEMDI, NVWIN,  DIAGHF, VEGETATION,   SDSCU,  CDSCUR, CBAJ,
     &  SLIFBR%I,SFBOR%R)
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE SEMIMP'
      ENDIF
!
!     11.8 AFFECTATION DES CONDITIONS AUX LIMITES.
!
      IF(.NOT.AVANT) THEN
      IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE LIMWAC'
        CALL LIMWAC
     &(F,      FBOR,   LIFBOR, NPTFR, NPLAN,  NF,     TETA, FREQ,
     & NPOIN2, NBOR,   AT, LT, DDC,   LIMSPE, FPMAXL, FETCHL , SIGMAL,
     & SIGMBL, GAMMAL, FPICL,  HM0L,  APHILL, TETA1L, SPRE1L,
     & TETA2L, SPRE2L, XLAMDL, X, Y,  KENT,   KSORT,
     & WAC_FILES(WACFO1)%LU, WAC_FILES(WACBI1)%LU,WAC_FILES(WACBI1)%FMT,
     & UV,     VV,     SPEULI, VENT,  VENSTA, GRAVIT, PRIVE,
     & NPRIV,  SPEC,   FRA,    DEPTH, FRABL,  BOUNDARY_COLOUR%I,
     & WAC_FILES(IMPSPE))
      IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE LIMWAC'
      ENDIF
!
!.....10.6 TEST POUR SAVOIR SI ON IMPRIME OU PAS.
!     """""""""""""""""""""""""""""""""""""""""""
      IMPRES=.FALSE.
      DEBRES=.FALSE.
      IF(LT.GE.GRADEB.AND.MOD(LT-GRADEB,GRAPRD).EQ.0) IMPRES=.TRUE.
      IF(LT.EQ.GRADEB) DEBRES=.TRUE.
!
      IF(IMPRES) THEN
!
!.....11.7 PASSAGE EN FREQUENCE ABSOLUE.
!     """""""""""""""""""""""""""""""""""""""""""""
!
        IF(COURAN.OR.PART.EQ.WAC_CPL_RUN) THEN
          IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE TRANSF'
          CALL TRANSF
!         WORK ARRAY UNTIL CALL ECRSPE BELOW
     &(   TSTOT, F,     FREQ, DFREQ, COSTET, SINTET, UC,     VC,
     &    XK,    ITR11, ITR12,ITR13, TRA31,  TRA32,  NPOIN2, NPLAN,
     &    NF,    RAISF, LT,   GRADEB,GRAPRD)
          IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE TRANSF'
        ENDIF
!
!.....11.9 IMPRESSION (EVENTUELLE) DES VARIABLES SUR LE MAILLAGE 2D.
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE DUMP2D'
        IF(COURAN.OR.PART.EQ.WAC_CPL_RUN) THEN
          CALL DUMP2D(TSTOT, NPOIN3*NF)
        ELSE
          CALL DUMP2D(F, NPOIN3*NF)
        ENDIF
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE DUMP2D'
!
        IF(WAC_FILES(WACRES)%NAME(1:1).NE.' ') THEN
           IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE BIEF_DESIMP'
           CALL BIEF_DESIMP(WAC_FILES(WACRES)%FMT,VARSOR,
     &              NPOIN2,WAC_FILES(WACRES)%LU,'STD',AT,
     &              LT,LISPRD,GRAPRD,
     &              SORLEO,SORIMP,MAXVAR,TEXTE,GRADEB,GRADEB)
          IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE BIEF_DESIMP'
        ENDIF
!
!.....11.10 IMPRESSION (EVENTUELLE) DES SPECTRES DIRECTIONNELS.
!
        IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE ECRSPE'
        IREC = (LT - GRADEB)/GRAPRD
        IF(COURAN.OR.PART.EQ.WAC_CPL_RUN) THEN
          CALL ECRSPE(TSTOT, TETA,  NPLAN, FREQ, NF, NF, NPOIN2, AT,
     &                IREC,  TSDER, NOLEO, NPLEO,
     &                WAC_FILES(WACLEO)%LU, WAC_FILES(WACLEO)%FMT,
     &                WAC_FILES(WACLEO)%NAME,
     &                DEBRES,TITCAS,DATE,  TIME, MESH%KNOLG%I,
     &                MESH,WAC_FILES(WACSPE)%LU, WAC_FILES(WACSPE)%NAME)
        ELSE
          CALL ECRSPE(F,     TETA,  NPLAN, FREQ, NF, NF, NPOIN2, AT,
     &                IREC,  TSDER, NOLEO, NPLEO,
     &                WAC_FILES(WACLEO)%LU, WAC_FILES(WACLEO)%FMT,
     &                WAC_FILES(WACLEO)%NAME,
     &                DEBRES,TITCAS,DATE,  TIME, MESH%KNOLG%I,
     &                MESH,WAC_FILES(WACSPE)%LU, WAC_FILES(WACSPE)%NAME)
        ENDIF
        IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE ECRSPE'
!
      ENDIF
!
!     RADIATION STRESSES COMPUTED HERE FOR TELEMAC INDEPENDENTLY
!     OF THE PRINTS TO RESULT FILE, WHICH IS NOT MANDATORY
!
      IF(PART.EQ.WAC_CPL_RUN.AND.LT_WAC.EQ.NIT) THEN
!       STSTOT WORK ARRAY (ABSOLUTE FREQUENCY) IN ALL THIS IF BLOCK
        CALL TRANSF(TSTOT, F,     FREQ, DFREQ, COSTET, SINTET, UC, VC,
     &              XK,    ITR11, ITR12,ITR13, TRA31,  TRA32,  NPOIN2,
     &              NPLAN, NF,    RAISF,1,     1,      1)
        CALL RADIAT(CPL_WAC_DATA%FX_WAC%R, CPL_WAC_DATA%FY_WAC%R,
     &              XK, TSTOT, CG, TSDER, TRA36, TRA37, TRA38, TRA39)
        IF(VENT) THEN
          CALL OV('X=Y     ', X=CPL_WAC_DATA%UV_WAC%R, Y=SUV%R,
     &            DIM1=NPOIN2)
          CALL OV('X=Y     ', X=CPL_WAC_DATA%VV_WAC%R, Y=SVV%R,
     &            DIM1=NPOIN2)
        ENDIF
        IF(INCLUS(COUPLING,'SISYPHE')) THEN
!         3 VARIABLES THAT WILL BE TRANSMITTED TO SISYPHE
!         ALL THIS IF BLOCK ADAPTED FROM DUMP2D
!         MEAN DIRECTION
          CALL TETMOY(CPL_WAC_DATA%DIRMOY_TEL%R, TSTOT, COSTET, SINTET,
     &    NPLAN,      FREQ,         DFREQ, NF,     NPOIN2,
     &    TAILF)
          IF(TRIGO) THEN
            DO IP=1,NPOIN2
              CPL_WAC_DATA%DIRMOY_TEL%R(IP) =
     &            (PISUR2-CPL_WAC_DATA%DIRMOY_TEL%R(IP))*GRADEG
            ENDDO
          ELSE
            DO IP=1,NPOIN2
              CPL_WAC_DATA%DIRMOY_TEL%R(IP) =
     &             CPL_WAC_DATA%DIRMOY_TEL%R(IP)*GRADEG
            ENDDO
          ENDIF
!         SIGNIFICANT WAVE HEIGHT
          CALL TOTNRJ(TRA37, TSTOT, FREQ, DFREQ, TAILF, NF, NPLAN,
     &                NPOIN2)
          DO IP=1,NPOIN2
            CPL_WAC_DATA%HM0_TEL%R(IP)=4.D0*SQRT(TRA37(IP))
          ENDDO
!         TPR5
          CALL FPREAD(CPL_WAC_DATA%TPR5_TEL%R, TSTOT, FREQ, DFREQ,
     &                NF, NPLAN, NPOIN2, 5.D0, TAILF)
          DO IP=1,NPOIN2
            CPL_WAC_DATA%TPR5_TEL%R(IP)=
     &      1.D0/MIN(MAX(CPL_WAC_DATA%TPR5_TEL%R(IP),FREQ(1)),FREQ(NF))
          ENDDO
!         NEAR BED ORBITAL VELOCITY
          CALL VITFON(CPL_WAC_DATA%ORBVEL_TEL%R, TSTOT, XK, DEPTH,
     &                DFREQ, NF, NPOIN2, NPLAN)
        ENDIF
!
      ENDIF
!
!------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TOMAWAC_TIMESTEP_END
#endif
!
!------------------------------------------------------------------
!
      ENDDO ! LT_WAC
!
!Fin COUPLAGE : fin du cycle IF(PART.NE.0)
      ENDIF
!
!=====C
!  12 C IMPRESSIONS GLOBALES (EVENTUELLES) EN FIN DE CALCUL.
!=====C=====================================================
!
!COUPLAGE TELEMAC-TOMAWAC : reset de la variable NIT (nombre
!         de pas de temps de TOMAWAC indique dans la fichier .cas)
      IF(PART.EQ.WAC_CPL_RUN) NIT=DUMMY
      IF(PRESENT(NIT_ORI)) THEN
        TOTAL_ITER = NIT_ORI
      ELSE
        TOTAL_ITER = NIT
      ENDIF
!Fin COUPLAGE
!
      IF(ABS(AT-AT0-TOTAL_ITER*DT).LT.1.D-6) THEN
!
        IF(GLOB) THEN
          CALL IMPR(LISPRD,NIT,AT,NIT,6)
          IF(DEBUG.GT.0) WRITE(LU,*) 'APPEL DE SOR3D'
          CALL SOR3D(F,  NPLAN, NF, NPOIN2, AT, UC, VC,
     &               UV, VV, DEPTH, VENT, COURAN.OR.PART.EQ.WAC_CPL_RUN,
     &               MAREE.OR.PART.EQ.WAC_CPL_RUN,
     &               TITCAS, WAC_FILES(WACRBI)%LU,
     &               WAC_FILES(WACRBI)%FMT, TSDER, MESH3D)
          IF(DEBUG.GT.0) WRITE(LU,*) 'RETOUR DE SOR3D'
        ENDIF
!
!----------------------------------------------------------------------
!
!       VALIDATION DES RESULTATS SUR LE FICHIER DE REFERENCES
!
        IF(VALID) CALL BIEF_VALIDA(BST1,TEXTE,
     &                     WAC_FILES(WACREF)%LU,WAC_FILES(WACREF)%FMT,
     &                     VARSOR,TEXTE,
     &                     WAC_FILES(WACRES)%LU,WAC_FILES(WACRES)%FMT,
     &                     MAXVAR,NPOIN2,NIT,NIT,ALIRE)
!
      ENDIF
!
!------------------------------------------------------------------
!
#if defined COMPAD
      CALL AD_TOMAWAC_END
#endif
!
!------------------------------------------------------------------
!
      RETURN
      END

