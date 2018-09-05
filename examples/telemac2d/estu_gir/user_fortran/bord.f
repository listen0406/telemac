!                    ***************
                     SUBROUTINE BORD
!                    ***************
!
     &(HBOR,UBOR,VBOR,TBOR,U,V,H,
     & ZF,NBOR,TRA05,TRA06,LIHBOR,LIUBOR,LITBOR,
     & XNEBOR,YNEBOR,NPOIN,NPTFR,NPTFR2,TEMPS,NDEBIT,NCOTE,NVITES,
     & NTRAC,NTRACE,NFRLIQ,NUMLIQ,KENT,KENTU,PROVEL,MASK,MESH,EQUA,
     & NOMIMP)
!
!***********************************************************************
! TELEMAC2D   V7P0                                   21/08/2010
!***********************************************************************
!
!brief    MODIFIES THE BOUNDARY CONDITIONS ARRAYS
!+                WHEN THEY VARY IN TIME.
!+
!
!note     THIS SUBROUTINE CAN BE COMPLETED BY THE USER DIRECTLY,
!+         OR THROUGH THE FUNCTIONS: Q , SL , TR , VIT
!
!history  J-M HERVOUET (LNHE)
!+        27/03/2008
!+        V5P9
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  J-M HERVOUET (LNHE)
!+        06/04/2012
!+        V6P2
!+   Original point numbers sent to functions SL, VIT and TR
!
!history  J-M HERVOUET (LNHE)
!+        25/04/2013
!+        V6P3
!+   A new test to see if NUMLIQ(K)>0 (it may happen with weirs that
!+   LIHBOR(K)=KENT and NUMLIQ(K)=0.
!
!history  J-M HERVOUET (LNHE)
!+        24/12/2013
!+        V7P0
!+   Stage-discharge curves Q(Z) now programmed.
!
!history  J-M HERVOUET (LNHE)
!+        18/07/2014
!+        V7P0
!+   When velocities imposed, values not initialised in the case of
!+   Thompson. Correction proposed by HRW (the values of U and V
!+   are in this case taken as the values at the previous time step).
!
!history  J,RIEHME (ADJOINTWARE)
!+        November 2016
!+        V7P2
!+   Replaced EXTERNAL statements to parallel functions / subroutines
!+   by the INTERFACE_PARALLEL
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| EQUA           |-->| STRING DESCRIBING THE EQUATIONS SOLVED
!| H              |-->| DEPTH AT TIME N
!| HBOR           |<->| PRESCRIBED DEPTH
!| LIHBOR         |-->| TYPE OF BOUNDARY CONDITIONS ON DEPTH
!| LITBOR         |-->| TYPE OF BOUNDARY CONDITIONS ON TRACERS
!| LIUBOR         |-->| TYPE OF BOUNDARY CONDITIONS ON VELOCITY
!| MASK           |-->| BLOCK OF MASKS FOR DIFFERENT BOUNDARY CONDITIONS
!| MESH           |-->| MESH STRUCTURE
!| NBOR           |-->| GLOBAL NUMBER OF BOUNDARY POINTS
!| NCOTE          |-->| NUMBER OF BOUNDARIES WITH PRESCRIBED ELEVATION
!|                |   | AS GIVEN IN THE PARAMETER FILE
!| NDEBIT         |-->| NUMBER OF BOUNDARIES WITH PRESCRIBED DISCHARGE
!|                |   | AS GIVEN IN THE PARAMETER FILE
!| NFRLIQ         |-->| NUMBER OF LIQUID BOUNDARIES
!| NOMIMP         |-->| NAME OF LIQUID BOUNDARIES FILE
!| NPOIN          |-->| NUMBER OF POINTS
!| NPTFR          |-->| NUMBER OF BOUNDARY POINTS
!| NPTFR2         |-->| NUMBER OF QUADRATIC BOUNDARY POINTS
!| NTRAC          |-->| NUMBER OF TRACERS
!| NTRACE         |-->| NUMBER OF BOUNDARIES WITH TRACER PRESCRIBED
!|                |   | AS GIVEN IN THE PARAMETER FILE
!| NUMLIQ         |-->| LIQUID BOUNDARY NUMBER OF BOUNDARY POINTS
!| NVITES         |-->| NUMBER OF BOUNDARIES WITH VELOCITY PRESCRIBED
!|                |   | AS GIVEN IN THE PARAMETER FILE
!| PROVEL         |-->| OPTION FOR VELOCITY PROFILES
!| TBOR           |<--| BLOCK WITH PRESCRIBED VALUES OF TRACERS
!| TEMPS          |-->| TIME IN SECONDS
!| TRA05          |-->| WORK ARRAY IN A BIEF_OBJ STRUCTURE
!| TRA06          |-->| WORK ARRAY IN A BIEF_OBJ STRUCTURE
!| U              |-->| X-COMPONENT OF VELOCITY AT TIME N
!| V              |-->| Y-COMPONENT OF VELOCITY AT TIME N
!| UBOR           |<->| X-COMPONENT OF PRESCRIBED VELOCITY
!| VBOR           |<->| Y-COMPONENT OF PRESCRIBED VELOCITY
!| XNEBOR         |-->| X-COMPONENT OF NORMAL VECTOR AT BOUNDARY NODES
!| YNEBOR         |-->| Y-COMPONENT OF NORMAL VECTOR AT BOUNDARY NODES
!| ZF             |-->| BOTTOM TOPOGRAPHY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_BORD => BORD
      USE DECLARATIONS_TELEMAC2D, ONLY: STA_DIS_CURVES,PTS_CURVES,QZ,
     &                                  FLUX_BOUNDARIES,MAXFRO,FRTYPE,
     &                                  TIDALTYPE,BOUNDARY_COLOUR,
     &                                  T2D_FILES,T2DFO1
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_IMAX,P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,NPTFR,NDEBIT,NCOTE,NVITES,NTRACE
      INTEGER, INTENT(IN) :: KENT,KENTU,NFRLIQ,NTRAC,NPTFR2
      INTEGER, INTENT(IN) :: PROVEL(*)
      INTEGER, INTENT(INOUT) :: LIHBOR(NPTFR),LIUBOR(NPTFR2)
      INTEGER, INTENT(IN) :: NUMLIQ(NPTFR),NBOR(NPTFR2)
      DOUBLE PRECISION, INTENT(IN) :: TEMPS
      DOUBLE PRECISION, INTENT(IN) :: ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: XNEBOR(NPTFR),YNEBOR(NPTFR)
      CHARACTER(LEN=20), INTENT(IN)   :: EQUA
      CHARACTER(LEN=144), INTENT(IN)  :: NOMIMP
      DOUBLE PRECISION, INTENT(INOUT) :: UBOR(NPTFR2,2),VBOR(NPTFR2,2)
      DOUBLE PRECISION, INTENT(INOUT) :: HBOR(NPTFR)
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: H,U,V,TRA05,TRA06,TBOR
      TYPE(BIEF_OBJ), INTENT(IN)      :: MASK,LITBOR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,MSK8,IFRLIQ,YADEB(MAXFRO),IERR,ITRAC,IFR,N,IELEB,KP1
!
      DOUBLE PRECISION Z,QIMP,ZMIN(MAXFRO)
!
      LOGICAL YAZMIN
!
      INTRINSIC MAX
!
!     PROVISOIRE
!
      DOUBLE PRECISION DIS_STA_CUR
      EXTERNAL         DIS_STA_CUR
!
!-----------------------------------------------------------------------
!
!
!
!GB*****************************************************************
!GB       DECLARATION SUPPLEMENTAIRES : Variables pour la marée
!GB********************************************************
!GB


!
!
!     variable pour calculer le temps universel et variables fonda:
      DOUBLE PRECISION ALF ,PI,Y100,AJUL4,NLUN, HT
      DOUBLE PRECISION  DD,JD,TUNIV,HSUN,SLUN,PLUN,TLUN,PSUN
!     periode des différentes ondes; nbre d'ondes max=120:
!     NSPECTR: nombre d'ondes du spectre. Si NSPECTR>120 changer taille des vecteurs
!     NONDES: nombre d'ondes selectionnées
      DOUBLE PRECISION TONDES (120)
!     facteurs nodaux u f + phase Vn:
      DOUBLE PRECISION UONDES(120),FONDES(120),VONDES(120)
!     amplitude et phase des ondes hn gn pour les Nondes en chaque noeud frontière:
      DOUBLE PRECISION AHN(50,120) , PHN(50,120)
!     Indices noeud frontière maritime et nombre d'ondes + nbr de noeuds frontires maritime et
!     d'ondes:
      INTEGER NPTFRL,IPTFRL,NPTFRLM,IONDES,NONDES,NSPECTR,NFO1
      INTEGER YY,MM,DAY,HOUR,MINU,SEC,AJUL,BJUL

!
      DOUBLE PRECISION NIVM(50)
      DOUBLE PRECISION PROF(NPOIN)
!

      SAVE AHN, PHN
!
!GB****************************************************
!GB     FIN DES DECLARATIONS SUPPLEMENTAIRES
!GB****************************************************
!
!
      DOUBLE PRECISION, POINTER :: X(:),Y(:)
      X=>MESH%X%R
      Y=>MESH%Y%R
!

      NFO1=T2D_FILES(T2DFO1)%LU
!     IF VELOCITY PROFILE OPTION 5 OR STAGE-DISCHARGE CURVE Q(Z):
!     THE MINIMUM ELEVATION OF EVERY BOUNDARY IS NEEDED
!
      YAZMIN=.FALSE.
      DO IFR=1,NFRLIQ
        ZMIN(IFR)=1.D99
        IF(PROVEL(IFR).EQ.5.OR.STA_DIS_CURVES(IFR).EQ.2) YAZMIN=.TRUE.
      ENDDO
      IF(YAZMIN) THEN
        DO K=1,NPTFR
          IFR=NUMLIQ(K)
          IF(IFR.GT.0) ZMIN(IFR)=MIN(ZMIN(IFR),ZF(NBOR(K))+H%R(NBOR(K)))
        ENDDO
        IF(NCSIZE.GT.1) THEN
          DO IFR=1,NFRLIQ
            ZMIN(IFR)=P_DMIN(ZMIN(IFR))
          ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      MSK8 = 8
!
!  INITIALISATION OF YADEB
!
      IF(NFRLIQ.GE.1) THEN
        DO K=1,NFRLIQ
          YADEB(K)=0
        ENDDO
      ENDIF
!--------------------------------------------------------------------
! L'amplitude de la maree est representee par une somme d'harmonique
! Nondes= nombre d'ondes, donnees lue ds fichier 26
! Pour chaque harmonique, l 'amplidude de l'onde n est calculée
!  An=Hn fn cos(sn*temps-gn+Vn+un)
! la détermination des différents termes se fait en plusieurs etapes
! Etape 1: lectures des donnees d'entree: Hn, gn et sn
!          Hn et gn sont fournies par le Shom
!          sn=2PI/Tn Tn est la periode
! Etape 2 calcul de un Vn et fn pour une date donnée, début du calcul
!-----------------------------------------------------------------------

!======================================================
! LECTURE DES DONNEES DE MAREES AU PREMIER PAS DE TEMPS
! Etape 1: Tn, Hn, gn
!======================================================
!
      PI=ACOS(-1.D0)
!BD   NB DE POINTS DU MODELE DE BD

!C CB a modifier pour 41 si seulement estuaire ou plus si aussi debit
! garonne et gironde 41+2*5=51
!.......NPTFRLM est le nombre de points de mer du modele.
      NPTFRLM = 28
!     print *, ' hello'


!

!   ordre des ondes en fct de leur amplitude decroissante
!    M2,S2,N2,M4, K2,O1,K1,MN4,M3,2N2,MS4,P1,Q1,MU2
! 26 ou NF01
      REWIND NFO1
! 27 o NF02



      READ(NFO1,*) NSPECTR

      READ(NFO1,*) NONDES

      DO IONDES =1,NONDES
        READ (NFO1,*) TONDES(IONDES)
      ENDDO

      DO IONDES =NONDES+1,NSPECTR
        READ (NFO1,*) TONDES(IONDES)
      ENDDO

!

!     plus utilise pour le moment
      DO IPTFRL = 1,NPTFRLM
!
!         READ(27,*)
!         READ(27,*)   NIVM(IPTFRL), ALF


        IONDES=1


!      Lecture des Hn et gn des Nondes pour les differents noeuds frontières
        READ(NFO1,*)

        DO IONDES =1,NONDES
          READ(NFO1,777) AHN(IPTFRL,IONDES),PHN(IPTFRL,IONDES)
        ENDDO

        DO IONDES =NONDES+1,NSPECTR
          READ(NFO1,777) AHN(IPTFRL,IONDES),PHN(IPTFRL,IONDES)
        ENDDO

        IONDES=1

!
!
! les phases sont calcul�es de mani�re � se recaler en temps par rapport
! au 06 avril 1999 22h (t=0 simu, TU)



!  Etape 2 calcul de un, fn, Vn
! ----------------------------------------------------------------
! ----------------------------------------------------------------
!        Definition de la date
!-----------------------------------------------------------------
! -------------------------------------------------------------------
!       year
        YY=1999
!       MONTH
        MM=4
! DAY
        DAY=8
        HOUR=22
        MINU=0
        SEC=0
!---------------------------------------------------------------
!         passage en calendrier Julien JD et temps universel Tuniv
!         jour 6 à 22h donne DDdd=6.917
!------------------------------------------------------------------

        DD=DAY+(HOUR*3600.D0+MINU*60.D0+SEC)/(24.D0*3600.D0)
        HT=HOUR+(MINU*60.D0+SEC)/3600.D0


        IF ((MM.EQ.2) .OR.(MM.EQ.1)) THEN
        YY=YY-1
        MM=MM+12
        ENDIF
        Y100=YY/100.D0
        AJUL=DINT(Y100)
        AJUL4=AJUL/4.D0
        BJUL=2.D0-AJUL+DINT(AJUL4)
!       reutilsation des var y100, ajul4

        Y100=365.25D0*YY
        AJUL4=30.6001D0*(MM+1)

        JD= DINT(Y100)+DINT(AJUL4)+DD +1720994.5D0+BJUL

        TUNIV=(JD-2415020.5D0)/36525.D0
!-------------------------------------------------------
!           calcul des variables fondamentales des astres
!            tlun, slun, hsun, plun, Nlun, psun
!----------------------------------------------------------
        SLUN=DMOD(277.0248D0+481267.8906D0*TUNIV
     &  +0.002D0*TUNIV**2.D0,360.D0)
        HSUN=DMOD(280.1895D0+36000.7689D0*TUNIV
     &           +0.0003D0*TUNIV**2D0,360.D0)
        TLUN=DMOD(15.D0*HT+HSUN-SLUN,360.D0)
        PLUN=DMOD(334.3853D0+4069.034D0*TUNIV
     &           -0.0103D0*TUNIV**2.D0,360.D0)

        NLUN=DMOD(100.8432D0+1934.142D0*TUNIV
     &           -0.0021D0*TUNIV**2.D0,360.D0)
        PSUN=DMOD(281.2209D0+1.7192D0*TUNIV
     &           +0.0005D0*TUNIV**2.D0,360.D0)
!-----------------------------------------------
! Calcul des un , facteurs nodaux de phases
!    M2,S2,N2,M4,K2,O1,K1,MN4,M3,2N2,MS4,P1,Q1,MU2
!       M2
        UONDES(1)=2.1D0*DSIN(PI*NLUN/180.D0)
!       S2
        UONDES(2)=0.D0
!       N2
        UONDES(3)=UONDES(1)
!       M4
!       uondes(4)=0.075d0*180.d0*sin(PI*Nlun/180.d0)/PI
        UONDES(4)=2.D0*UONDES(1)
!       K2 attention a changer
        UONDES(5)=24.97D0*DSIN(PI*NLUN/180.D0)
        UONDES(6)=-10.8D0*DSIN(PI*NLUN/180.D0)
!       k1 à changer aussi
        UONDES(7)=11.36D0*DSIN(PI*NLUN/180.D0)

        UONDES(8)=2.D0*UONDES(1)
        UONDES(9)=0.056D0*180.D0*DSIN(PI*NLUN/180.D0)/PI
        UONDES(10)=2.1D0*DSIN(PI*NLUN/180.D0)
        UONDES(11)=2.1D0*DSIN(PI*NLUN/180.D0)
        UONDES(12)=0.D0
        UONDES(13)=-10.8D0*DSIN(PI*NLUN/180.D0)
        UONDES(14)=2.1D0*DSIN(PI*NLUN/180.D0)
!       do IONDES =1,NONDES
!       do IONDES =NONDES+1,NSPECTR
!         print *,IONDES, Tondes(IONDES)
!       enddo


! Calcul de VN phase de l 'astre perturbateur



        IONDES=1

        VONDES (1)=MOD(2.D0*TLUN,360.D0)
        VONDES (2)=MOD(2.D0*TLUN+2.D0*SLUN-2.D0*HSUN,360.D0)
        VONDES (3)=MOD(2.D0*TLUN-SLUN+PLUN,360.D0)
        VONDES (4)=MOD(4.D0*TLUN,360.D0)
        VONDES (5)=MOD(2.D0*TLUN+2.D0*SLUN,360.D0)
        VONDES (6)=MOD(TLUN-SLUN,360.D0)
        VONDES (7)=MOD(TLUN+SLUN,360.D0)
        VONDES (8)=MOD(4.D0*TLUN-SLUN+PLUN,360.D0)
        VONDES (9)=MOD(3.D0*TLUN,360.D0)
        VONDES (10)=MOD(2.D0*TLUN-2.D0*SLUN+2.D0*PLUN,360.D0)
        VONDES (11)=MOD(4.D0*TLUN+2.D0*SLUN-2.D0*HSUN,360.D0)
        VONDES (12)=MOD(TLUN+SLUN-2.D0*HSUN,360.D0)
        VONDES (13)=MOD(TLUN-2.D0*SLUN+PLUN,360.D0)
        VONDES (14)=MOD(2.D0*TLUN-4.D0*SLUN+4.D0*HSUN,360.D0)



! Calcul des fn, facteurs nodaux en amplitudes
        DO IONDES =1,NONDES
          FONDES (IONDES)=1.D0
        ENDDO

        IONDES=1


        FONDES(1)=1.D0-0.037D0*DCOS(PI*NLUN/180.D0)
        FONDES(3)=FONDES(1)
        FONDES(4)=FONDES(1)**2.D0
        FONDES(5)=1.024D0+0.436D0*DCOS(PI*NLUN/180.D0)
        FONDES(6)=1.009D0+0.187D0*DCOS(PI*NLUN/180.D0)
!       fondes (6)=0.D0
!       fondes(7)=0.D0
        FONDES(7)=1.006+0.198*DCOS(PI*NLUN/180.D0)
        FONDES (8)=FONDES(1)**2.D0
        FONDES (9)=1.D0-0.056D0*DCOS(PI*NLUN/180.D0)
        FONDES(10)=1.0D0-0.037D0*DCOS(PI*NLUN/180.D0)
        FONDES(11)=1.0D0-0.037D0*DCOS(PI*NLUN/180.D0)

        FONDES(13)=1.009D0+0.187D0*DCOS(PI*NLUN/180.D0)
        FONDES(14)=1.0D0-0.037D0*DCOS(PI*NLUN/180.D0)

!       do IONDES =1,NONDES
!         do IONDES =NONDES+1,NSPECTR
!        print *,IONDES, Vondes(IONDES),fondes(Iondes),
!     * uondes(Iondes)
!       enddo
! calcul des dephasages gn-Vn-un


        DO IONDES=1,NONDES
          PHN(IPTFRL,IONDES) = (PHN(IPTFRL,IONDES)-UONDES(IONDES)
     &            -VONDES(IONDES)) / 360.D0
        ENDDO
! ----------------------------------------------------------------------


!
!            PREMIERE VALEUR SUSPECTE FIDE FL + PAS DE FACTEUR NODAL
!
      ENDDO
! 777      FORMAT(16X,F4.2,5X,F5.1)
  777 FORMAT(F9.3,F9.3)
!XC       ENDIF
!
!======================================================
! CALCUL DE LA MAREE: amplitude
!======================================================
!
!
!-----------------------------------------------------------------------
!
!  LOOP ON ALL BOUNDARY POINTS
      IPTFRL = 1
      DO K=1,NPTFR
!
!
!
        IF(LIHBOR(K).EQ.KENT) THEN
!


          IONDES=1
          PROF(K)=0.D0

            DO IONDES=1,NONDES

!             PROF (K)= amplitude de la marée A au noeud K
!             A=AM2+AS2+AN2+AM4
!             An=Hn*fn*cos(sn*temps-gn+un+Vn)

              PROF(K)=PROF(K)+AHN(IPTFRL,IONDES)*FONDES(IONDES)
     &        *COS(2.D0*PI*(TEMPS/TONDES(IONDES)-PHN(IPTFRL,IONDES)))
            ENDDO
!           ajout du niveau moyen et de la bathy
!           HBOR(K) = -ZF(NBOR(K)) + NIVM(IPTFRL) + PROF(K)+0.312d0
            HBOR(K) = -ZF(NBOR(K)) + 0.2D0+ PROF(K)
!
!GB
            IPTFRL=IPTFRL+1
        ENDIF

!
!NC...On n'impose pas les vitesses
!
!      IF(LIUBOR(K).EQ.KENTU) THEN
!
!      UM2 = AUM2(IPTFRL) * COS(2.D0*PI*(TEMPS/TM2-PUM2(IPTFRL)))
!      US2 = AUS2(IPTFRL) * COS(2.D0*PI*(TEMPS/TS2-PUS2(IPTFRL)))
!      UN2 = AUN2(IPTFRL) * COS(2.D0*PI*(TEMPS/TN2-PUN2(IPTFRL)))
!      UM4 = AUM4(IPTFRL) * COS(2.D0*PI*(TEMPS/TM4-PUM4(IPTFRL)))
!      VM2 = AVM2(IPTFRL) * COS(2.D0*PI*(TEMPS/TM2-PVM2(IPTFRL)))
!      VS2 = AVS2(IPTFRL) * COS(2.D0*PI*(TEMPS/TS2-PVS2(IPTFRL)))
!      VN2 = AVN2(IPTFRL) * COS(2.D0*PI*(TEMPS/TN2-PVN2(IPTFRL)))
!      VM4 = AVM4(IPTFRL) * COS(2.D0*PI*(TEMPS/TM4-PVM4(IPTFRL)))
!      MODU = UM2 + UN2 + US2 + UM4
!     MODV = VM2 + VN2 + VS2 + VM4
!
!XC      IF (TEMPS.LT.1800.D0) THEN
!XC        MODU=MODU*(TEMPS/1800.D0)
!XC        MODV=MODV*(TEMPS/1800.D0)
!XC     ENDIF
!
!      IPTFRL=IPTFRL+1
!      ENDIF
!
!  DISCHARGE IMPOSED: VARIOUS OPTIONS ACCORDING TO PROVEL
!                 ONE USES THE VALUES PROVIDED BY THE USER
!                 AS VELOCITY PROFILE.
!                 UBOR(K,2) AND VBOR(K,2) ARE THE VALUES OF
!                 THE CONLIM FILE, AND ARE CONSERVED.
!
      IF(LIUBOR(K).EQ.KENT.AND.
     &  (NDEBIT.GT.0.OR.NOMIMP(1:1).NE.' ')) THEN
        IFR=NUMLIQ(K)
        IF(PROVEL(IFR).EQ.1) THEN
!         CONSTANT NORMAL PROFILE
          UBOR(K,1) = -XNEBOR(K)
          VBOR(K,1) = -YNEBOR(K)
        ELSEIF(PROVEL(IFR).EQ.2) THEN
!         PROFILE PROVIDED BY THE USER
          UBOR(K,1) = UBOR(K,2)
          VBOR(K,1) = VBOR(K,2)
        ELSEIF(PROVEL(IFR).EQ.3) THEN
!         NORMAL VELOCITY PROVIDED IN UBOR
          UBOR(K,1) = -XNEBOR(K)*UBOR(K,2)
          VBOR(K,1) = -YNEBOR(K)*UBOR(K,2)
        ELSEIF(PROVEL(IFR).EQ.4) THEN
!         NORMAL PROFILE IN SQUARE ROOT OF H
          UBOR(K,1) = -XNEBOR(K) * SQRT(MAX(H%R(NBOR(K)),0.D0))
          VBOR(K,1) = -YNEBOR(K) * SQRT(MAX(H%R(NBOR(K)),0.D0))
        ELSEIF(PROVEL(IFR).EQ.5) THEN
!         NORMAL PROFILE IN SQUARE ROOT OF H, BUT VIRTUAL H
!         DEDUCED FROM LOWEST FREE SURFACE OF THE BOUNDARY
          UBOR(K,1)=-XNEBOR(K)*SQRT(MAX(ZMIN(IFR)-ZF(NBOR(K)),0.D0))
          VBOR(K,1)=-YNEBOR(K)*SQRT(MAX(ZMIN(IFR)-ZF(NBOR(K)),0.D0))
        ELSE
          WRITE(LU,*) 'BOUNDARY ',IFR
          WRITE(LU,*) 'VELOCITY PROFILE ',PROVEL(IFR),
     &                ' NOT IMPLEMENTED YET'
          WRITE(LU,*) 'PLEASE GIVE A VALUE BETWEEN 1 AND 5'
          CALL PLANTE(1)
          STOP
        ENDIF
!       ONE DOES NOT SET VELOCITY IF THERE IS NO WATER.
        IF(H%R(NBOR(K)).LT.1.D-3) THEN
          UBOR(K,1) = 0.D0
          VBOR(K,1) = 0.D0
        ENDIF
!       U AND V INITIALISED WITH THE IMPOSED VALUES
        U%R(NBOR(K)) = UBOR(K,1)
        V%R(NBOR(K)) = VBOR(K,1)
        YADEB(NUMLIQ(K))=1
      ENDIF
!
!  VELOCITY IMPOSED: ONE USES THE OUTGOING DIRECTION
!                    PROVIDED BY THE USER.
!
      IF(LIUBOR(K).EQ.KENTU.AND.
     &  (NVITES.NE.0.OR.NOMIMP(1:1).NE.' ')) THEN
!       POINTS ON WEIRS HAVE NUMLIQ(K)=0
        IF(NUMLIQ(K).GT.0) THEN
          IFR=NUMLIQ(K)
          IF(PROVEL(IFR).EQ.1) THEN
            N=NBOR(K)
            IF(NCSIZE.GT.1) N=MESH%KNOLG%I(N)
            UBOR(K,1) = - XNEBOR(K) * VIT(NUMLIQ(K),N)
            VBOR(K,1) = - YNEBOR(K) * VIT(NUMLIQ(K),N)
          ELSEIF(PROVEL(IFR).EQ.2) THEN
            UBOR(K,1) = UBOR(K,2)
            VBOR(K,1) = VBOR(K,2)
          ELSEIF(PROVEL(IFR).EQ.3) THEN
            UBOR(K,1) = - XNEBOR(K) * UBOR(K,2)
            VBOR(K,1) = - YNEBOR(K) * UBOR(K,2)
          ELSE
            WRITE(LU,*) 'BOUNDARY ',IFR
            WRITE(LU,*) 'PROFILE ',PROVEL(IFR),
     &                  ' ASKED'
            WRITE(LU,*) 'IMPOSSIBLE COMBINATION'
            CALL PLANTE(1)
            STOP
          ENDIF
!         U AND V INITIALISED WITH THE IMPOSED VALUES
!         IF NOT IN THOMPSON MODE
          IF(FRTYPE(IFR).NE.2) THEN
            U%R(NBOR(K)) = UBOR(K,1)
            V%R(NBOR(K)) = VBOR(K,1)
          ENDIF
        ENDIF
      ENDIF
!
!  IMPOSED TRACER
!
      IF(NTRAC.GT.0) THEN
        DO ITRAC=1,NTRAC
        IF(LITBOR%ADR(ITRAC)%P%I(K).EQ.KENT.AND.
     &    (NTRACE.GT.0.OR.NOMIMP(1:1).NE.' ')) THEN
!         THE CASE NUMLIQ(K)=0 CORRESPONDS TO A SINGULARITY INITIALLY
!         DECLARED AS A SOLID BOUNDARY AND FOR WHICH
!         TBOR IS FILLED IN CLHUVT
          IF(NUMLIQ(K).GT.0) THEN
            N=NBOR(K)
            IF(NCSIZE.GT.1) N=MESH%KNOLG%I(N)
            Z = TR(NUMLIQ(K),ITRAC,N,IERR)
            IF(IERR.EQ.0) TBOR%ADR(ITRAC)%P%R(K) = Z
          ENDIF
        ENDIF
        ENDDO
      ENDIF
!
      ENDDO ! K
!
!-----------------------------------------------------------------------
!
!     AUTOMATIC TIDAL BOUNDARY CONDITIONS
!
      IF(TIDALTYPE.GE.1) CALL TIDAL_MODEL_T2D()
!
!-----------------------------------------------------------------------
!
!  QUADRATIC VELOCITIES
!
      IF(U%ELM .EQ.13)THEN
        DO IELEB=1,MESH%NELEB
          K  =MESH%IKLBOR%I(IELEB)
          KP1=MESH%IKLBOR%I(IELEB+MESH%NELEBX)
          IF(LIUBOR(K+NPTFR).EQ.KENT.AND.
     &      (NDEBIT.GT.0.OR.NOMIMP(1:1).NE.' ')) THEN
            U%R(NBOR(K+NPTFR)) = (UBOR(K,1)+UBOR(KP1,1))*0.5D0
            V%R(NBOR(K+NPTFR)) = (VBOR(K,1)+VBOR(KP1,1))*0.5D0
          ENDIF
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!  CASE OF DISCHARGE IMPOSED:
!
!  LOOP ON LIQUID BOUNDARIES
!
      IF(NFRLIQ.NE.0) THEN
!
        DO IFRLIQ = 1 , NFRLIQ
!
          IF(NDEBIT.GT.0.OR.NOMIMP(1:1).NE.' ') THEN
!
!           ONE TAKES THE MASK OF LIQUID BOUNDARIES MSK8, WHICH IS
!           EQUAL TO THE MASK OF THE DISCHARGE IMPOSED ON A DISCHARGE
!           IMPOSED BOUNDARY. THIS MAKES IT POSSIBLE TO CHANGE A FREE
!           VELOCITY BOUNDARY TO A DISCHARGE IMPOSED TO A LEVEL IMPOSED
!           BOUNDARY, IN SPITE OF THE FACT THAT THE MASKS ARE MADE IN
!           PROPIN BEFORE THE CALL TO BORD
!
            IF(NCSIZE.GT.1) YADEB(IFRLIQ)=P_IMAX(YADEB(IFRLIQ))
            IF(YADEB(IFRLIQ).EQ.1) THEN
              IF(STA_DIS_CURVES(IFRLIQ).EQ.2) THEN
                QIMP=DIS_STA_CUR(IFRLIQ,PTS_CURVES(IFRLIQ),QZ,NFRLIQ,
     &                           ZMIN(IFRLIQ))
              ELSE
                QIMP=Q(IFRLIQ)
              ENDIF
              CALL DEBIMP(QIMP,UBOR,VBOR,U,V,H,NUMLIQ,
     &                    IFRLIQ,TRA05,TRA06,
     &                    NPTFR,MASK%ADR(MSK8)%P%R,MESH,MESH%KP1BOR%I,
     &                    EQUA)
            ENDIF
!
          ENDIF
!
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!  QUADRATIC VELOCITIES
!
      IF(U%ELM.EQ.13) THEN
        DO IELEB=1,MESH%NELEB
          K  =MESH%IKLBOR%I(IELEB)
          KP1=MESH%IKLBOR%I(IELEB+MESH%NELEBX)
          UBOR(K+NPTFR,1) =(UBOR(K,1)+UBOR(KP1,1))*0.5D0
          VBOR(K+NPTFR,1) =(VBOR(K,1)+VBOR(KP1,1))*0.5D0
        ENDDO
      ENDIF

      IF(NCSIZE.GT.1) CALL PARCOM_BORD(HBOR,1,MESH)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
