      MODULE PADINE_MOD
!******************************************************************
!     THAT MODULE CONTAINS THE VARIABLES AND SUBROUTINES
!     NEEDED TO SEPARATE SPECTRUM ACCORDING WITS (H&P)
!******************************************************************
      INTEGER NM_TOT, NM_PIC, PIC_SI
      INTEGER, DIMENSION(:,:),ALLOCATABLE :: JD_VOI, JF_VOI, SYSPI2
      INTEGER, DIMENSION(:,:),ALLOCATABLE :: K0_PIC,K1_PIC,K2_PIC,K3_PIC
      INTEGER, DIMENSION(:,:),ALLOCATABLE :: K4_PIC,K5_PIC,K6_PIC,K_STAS
      INTEGER, DIMENSION(:),ALLOCATABLE :: G0_PIC, G1_PIC, G2_PIC,
     &     G3_PIC,G4_PIC, G6_PIC, G_BETA, G_PISW,G_PIWS
      INTEGER, DIMENSION(:),ALLOCATABLE :: ORDO_FP, N_COMP, COMB, INDICE

      DOUBLE PRECISION, DIMENSION(:),ALLOCATABLE :: M0_PIC, M0_NSW, 
     &     M0_NWS, M1_PIC, M2_PIC, M3_PIC, M4_PIC, M6_PIC, M_BID
      DOUBLE PRECISION, DIMENSION(:),ALLOCATABLE ::A_RMS, HS, SIGMA, CP, 
     &      LAMBDA, SLOPE, EPS
      DOUBLE PRECISION, DIMENSION(:),ALLOCATABLE :: FPX, FPY, DELF2B,
     &     FX_BI, FY_BI, FX_B2I, FY_B2I, M_BETA
      DOUBLE PRECISION, DIMENSION(:),ALLOCATABLE :: TETA_P, TETA2, 
     &     FR_MOY, FM01, SIN_T, COS_T
      DOUBLE PRECISION WSCOEF, KAPPA, COEF_A, COEF_B, KSI
      DOUBLE PRECISION FPICTO, DPICTO, TPICTO, TM01TO, HS_TOT, TETATO
      SAVE
      PRIVATE
      PUBLIC :: INIT_PADINE, DEALLOC_PADINE, SEPIX,
     &     WSCOEF, KAPPA, COEF_A, COEF_B, KSI,
     &     K1_PIC, K4_PIC, K5_PIC,
     &     G1_PIC, G_BETA, G_PIWS, G_PISW, G4_PIC,
     &     JD_VOI, JF_VOI, SYSPI2, ORDO_FP,
     &     HS, TETA_P, TETA2, SIGMA, EPS, SLOPE, LAMBDA, CP, FR_MOY,
     &     A_RMS, FM01, M0_NWS, M0_NSW, M0_PIC, M3_PIC, PIC_SI, 
     &     FPICTO, DPICTO, TPICTO, TM01TO, HS_TOT, TETATO
      CONTAINS
      
      SUBROUTINE INIT_PADINE(NFREQ,NBDIR) 
      IMPLICIT NONE
      INTEGER NFREQ,NBDIR
      
!      INTEGER NM_TOT, NM_PIC
      INTEGER JD, JF, KK
      NM_TOT=NFREQ*NBDIR
      NM_PIC=1152 ! COULD BE 10 .... 
      ALLOCATE(JD_VOI(9,NM_TOT))
      ALLOCATE(JF_VOI(9,NM_TOT))
      ALLOCATE(SYSPI2(5,NM_PIC))
      ALLOCATE(K0_PIC(NBDIR, NFREQ))
      ALLOCATE(K1_PIC(NBDIR, NFREQ))
      ALLOCATE(K2_PIC(NBDIR, NFREQ))
      ALLOCATE(K3_PIC(NBDIR, NFREQ))
      ALLOCATE(K4_PIC(NBDIR, NFREQ))
      ALLOCATE(K5_PIC(NBDIR, NFREQ))
      ALLOCATE(K6_PIC(NBDIR, NFREQ))
      ALLOCATE(K_STAS(NBDIR, NFREQ))
      ALLOCATE(G0_PIC(NM_PIC))
      ALLOCATE(G1_PIC(NM_PIC))
      ALLOCATE(G2_PIC(NM_PIC))
      ALLOCATE(G3_PIC(NM_PIC))
      ALLOCATE(G4_PIC(NM_PIC))
      ALLOCATE(G6_PIC(NM_PIC))
      ALLOCATE(G_BETA(NM_PIC))
      ALLOCATE(G_PISW(NM_PIC))
      ALLOCATE(G_PIWS(NM_PIC))
      ALLOCATE(ORDO_FP(NM_PIC))
      ALLOCATE(N_COMP(NM_PIC))
      ALLOCATE(M0_PIC(NM_PIC))
      ALLOCATE(M0_NSW(NM_PIC))
      ALLOCATE(M0_NWS(NM_PIC))
      ALLOCATE(M1_PIC(NM_PIC))
      ALLOCATE(M2_PIC(NM_PIC))
      ALLOCATE(M3_PIC(NM_PIC))
      ALLOCATE(M4_PIC(NM_PIC))
      ALLOCATE(M6_PIC(NM_PIC))
      ALLOCATE(A_RMS(NM_PIC))
      ALLOCATE(HS(NM_PIC))
      ALLOCATE(SIGMA(NM_PIC))
      ALLOCATE(CP(NM_PIC))
      ALLOCATE(LAMBDA(NM_PIC))
      ALLOCATE(SLOPE(NM_PIC))
      ALLOCATE(EPS(NM_PIC))
      ALLOCATE(FPX(NM_PIC))
      ALLOCATE(FPY(NM_PIC))
      ALLOCATE(DELF2B(NM_PIC))
      ALLOCATE(FX_BI(NM_PIC))
      ALLOCATE(FY_BI(NM_PIC))
      ALLOCATE(FX_B2I(NM_PIC))
      ALLOCATE(FY_B2I(NM_PIC))
      ALLOCATE(M_BETA(NM_PIC))
      ALLOCATE(COMB(NM_PIC))
      ALLOCATE(INDICE(NM_PIC))
      ALLOCATE(M_BID(NM_PIC))
      ALLOCATE(TETA_P(NM_PIC))
      ALLOCATE(TETA2(NM_PIC))
      ALLOCATE(FR_MOY(NM_PIC))
      ALLOCATE(FM01(NM_PIC))
      ALLOCATE(COS_T(NM_PIC))
      ALLOCATE(SIN_T(NM_PIC))      
!.......Cas general : on traite toutes les frequences, de 1 a NFREQ
!       """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""
!       Definition de chaque couple (jd,jf) par un indice 1D k=(jf-1)*nbdir+jd 
!       Introduction des matrices JD_VOI et JF_VOI qui permettent de stocker
!       les indices 2D numero de la frequence (JF) et numero de la direction (JD)
!       de chaque point.
!       JD_VOI et JF_VOI sont des matrices de dimension (9,Kmax) ou les num 1 a 8
!       correspondent au numero du voisin du point d'indice K et 9 au point lui-meme.
!     -------------------------------------------------------------------
!...... CONVENTION DE LA NUMEROTATION DES VOISINS :
!       correspondant a l'indice K. le sens des voisins est horaire si k=1 
!       correspond au point du tableau en bas a gauche, le sens est 
!       antihoraire si k=1 est le point en haut a gauche. 
!        => un choix arbitraire de representation.
!     -------------------------------------------------------------------
!...... CONVENTION DE LA NUMEROTATION DES INDICES K :
!       ici dans ce programme, k=1 est en bas a gauche. 
!       direction angulaire croissante : de gauche a droite
!       frequence croissante : de bas en haut. 
!       le schema hanson et phillips possede la convention inverse
!     -------------------------------------------------------------------
        DO JF=1,NFREQ
          DO JD=1,NBDIR
            KK=(JF-1)*NBDIR+JD     
            JF_VOI(1,KK)=JF           
            JF_VOI(5,KK)=JF  
            JF_VOI(2,KK)=JF+1
            JF_VOI(3,KK)=JF+1
            JF_VOI(4,KK)=JF+1
            JF_VOI(6,KK)=JF-1    
            JF_VOI(7,KK)=JF-1
            JF_VOI(8,KK)=JF-1
            JF_VOI(9,KK)=JF  
            JD_VOI(1,KK)=JD-1
            JD_VOI(2,KK)=JD-1
            JD_VOI(8,KK)=JD-1
            JD_VOI(4,KK)=JD+1
            JD_VOI(5,KK)=JD+1
            JD_VOI(6,KK)=JD+1
            JD_VOI(3,KK)=JD
            JD_VOI(7,KK)=JD
            JD_VOI(9,KK)=JD
          ENDDO
        ENDDO
 !..........Cas particuliers  (KK a 3, 5 ou 8 voisins)
!          """""""""""""""""
       DO JD=1,NBDIR 
!.............cas JF=1  
          JF_VOI(6,JD)=0    
          JF_VOI(7,JD)=0       
          JF_VOI(8,JD)=0
!.............Cas JF=NFREQ
          JF_VOI(2,((NFREQ-1)*NBDIR+JD))=0       
          JF_VOI(3,((NFREQ-1)*NBDIR+JD))=0
          JF_VOI(4,((NFREQ-1)*NBDIR+JD))=0
        ENDDO
        DO JF=1,NFREQ       
! ............Cas JD=1
          JD_VOI(1,((JF-1)*NBDIR)+1)=NBDIR  
          JD_VOI(2,((JF-1)*NBDIR)+1)=NBDIR
          JD_VOI(8,((JF-1)*NBDIR)+1)=NBDIR
!.............Cas JD=NBDIR
          JD_VOI(4,(JF*NBDIR))=1
          JD_VOI(5,(JF*NBDIR))=1
          JD_VOI(6,(JF*NBDIR))=1
        ENDDO
      RETURN

      END SUBROUTINE 

      SUBROUTINE DEALLOC_PADINE
      
      IF (ALLOCATED(JD_VOI)) DEALLOCATE(JD_VOI)
      IF (ALLOCATED(JF_VOI)) DEALLOCATE(JF_VOI)
      IF (ALLOCATED(SYSPI2)) DEALLOCATE(SYSPI2)
      IF (ALLOCATED(K0_PIC)) DEALLOCATE(K0_PIC)
      IF (ALLOCATED(K1_PIC)) DEALLOCATE(K1_PIC)
      IF (ALLOCATED(K2_PIC)) DEALLOCATE(K2_PIC)
      IF (ALLOCATED(K3_PIC)) DEALLOCATE(K3_PIC)
      IF (ALLOCATED(K4_PIC)) DEALLOCATE(K4_PIC)
      IF (ALLOCATED(K5_PIC)) DEALLOCATE(K5_PIC)
      IF (ALLOCATED(K6_PIC)) DEALLOCATE(K6_PIC)
      IF (ALLOCATED(K_STAS)) DEALLOCATE(K_STAS)
      IF (ALLOCATED(G0_PIC)) DEALLOCATE(G0_PIC)
      IF (ALLOCATED(G1_PIC)) DEALLOCATE(G1_PIC)
      IF (ALLOCATED(G2_PIC)) DEALLOCATE(G2_PIC)
      IF (ALLOCATED(G3_PIC)) DEALLOCATE(G3_PIC)
      IF (ALLOCATED(G4_PIC)) DEALLOCATE(G4_PIC)
      IF (ALLOCATED(G6_PIC)) DEALLOCATE(G6_PIC)
      IF (ALLOCATED(G_BETA)) DEALLOCATE(G_BETA)
      IF (ALLOCATED(G_PISW)) DEALLOCATE(G_PISW)
      IF (ALLOCATED(G_PIWS)) DEALLOCATE(G_PIWS)
      IF (ALLOCATED(ORDO_FP)) DEALLOCATE(ORDO_FP)
      IF (ALLOCATED(N_COMP)) DEALLOCATE(N_COMP)
      IF (ALLOCATED(M0_PIC))  DEALLOCATE(M0_PIC)
      IF (ALLOCATED(M0_NSW))  DEALLOCATE(M0_NSW)
      IF (ALLOCATED(M0_NWS))  DEALLOCATE(M0_NWS)
      IF (ALLOCATED(M1_PIC))  DEALLOCATE(M1_PIC)
      IF (ALLOCATED(M2_PIC))  DEALLOCATE(M2_PIC)
      IF (ALLOCATED(M3_PIC))  DEALLOCATE(M3_PIC)
      IF (ALLOCATED(M4_PIC))  DEALLOCATE(M4_PIC)
      IF (ALLOCATED(M6_PIC))  DEALLOCATE(M6_PIC)
      IF (ALLOCATED(A_RMS))  DEALLOCATE(A_RMS)
      IF (ALLOCATED(HS))  DEALLOCATE(HS)
      IF (ALLOCATED(SIGMA))  DEALLOCATE(SIGMA)
      IF (ALLOCATED(CP))  DEALLOCATE(CP)
      IF (ALLOCATED(LAMBDA))  DEALLOCATE(LAMBDA)
      IF (ALLOCATED(SLOPE))  DEALLOCATE(SLOPE)
      IF (ALLOCATED(EPS))  DEALLOCATE(EPS)
      IF (ALLOCATED(FPX)) DEALLOCATE(FPX)
      IF (ALLOCATED(FPY)) DEALLOCATE(FPY)
      IF (ALLOCATED(DELF2B)) DEALLOCATE(DELF2B)
      IF (ALLOCATED(FX_BI)) DEALLOCATE(FX_BI)
      IF (ALLOCATED(FY_BI)) DEALLOCATE(FY_BI)
      IF (ALLOCATED(FX_B2I)) DEALLOCATE(FX_B2I)
      IF (ALLOCATED(FY_B2I)) DEALLOCATE(FY_B2I)
      IF (ALLOCATED(M_BETA)) DEALLOCATE(M_BETA)
      IF (ALLOCATED(COMB)) DEALLOCATE(COMB)
      IF (ALLOCATED(INDICE)) DEALLOCATE(INDICE)
      IF (ALLOCATED(M_BID)) DEALLOCATE(M_BID)
      IF (ALLOCATED(TETA_P)) DEALLOCATE(TETA_P)
      IF (ALLOCATED(TETA2)) DEALLOCATE(TETA2)
      IF (ALLOCATED(FR_MOY)) DEALLOCATE(FR_MOY)
      IF (ALLOCATED(FM01)) DEALLOCATE(FM01)
      IF (ALLOCATED(COS_T)) DEALLOCATE(COS_T)
      IF (ALLOCATED(SIN_T)) DEALLOCATE(SIN_T)
      RETURN
      END SUBROUTINE 

!     *****************
      SUBROUTINE SEPIX
!     *****************
     &     ( SPE3D , NBDIR , NFREQ , NPOIN, TETA, FREQ,
     &     DFREQ, N_PICS, UV, VV, VENT,
     &     HM0_SYS, TP_SYS, TMOY_SYS, DMOY_SYS)
!
!     ==================================================================
!     1. Explication sur les variables employees :
!     ==================================================================

!     Les indices JD, JF, K sont utilises pour le balayage du spectre 
!     (Direction, Frequence, Indice) 
!     Les resultats de definition et groupement des systemes d etats de
!     mer sont stockes dans des variables transmises a chaque etape : 
!       - Les groupes ki_PIC(JD,JF)    i allant de 1 a N_PICS 
!       - indices des systemes d'etats de mer Gi_PIC(I_PICS)  
!       - La variance des systemes Mi_PIC(I_PICS)
! 
! 
!   STEP 1 : G0_PIC(I_PICS)=N   K0_PIC(JD,JF)=KK  ordre de detection des pics
!   """"""   G1_PIC(I_PICS)=N   K1_PIC(JD,JF)=KK  ordre des indices 1D croissant
!            M0_PIC(I_PICS)  variance des pics selon l'ordre des indices 1D croissant  
!
!   STEP 2 : L'ordre des indices 1D croissant est conserve pour la differentiation
!   """""""  de la mer du vent et de la houle
!           G1_PIC(I_PICS)=N  K1_PIC(JD,JF)=KK  meme definition
!           Pas de calcul de variance 
!
!   STEP 3 - Combinaison des systemes de houle selon le critere 1 : 
!   """""""""""""""""""""""""""""""""""""""""""""""""""""""""""""" 
!   INITIALISATION : Nouvel ordre, differentiation de la mer de vent et 
!   des pics de houle. Les 1ers pics correspondent a la detection des 
!   systemes de houle selon l'indice du pic croissant.
!   Le / Les derniers systemes correspondent aux systemes de mer de vent 
!   et sont regroupes  
!   Realisation d'un nouveau calcul de variance pour chaque systeme, les
!   resultats sont identiques a ceux de l'etape 1 (permet une verification)
!          => ce deuxieme calcul a ete supprime
!
!   Apres calcul : M1_PICS(step3)=M0_PICS(step1)  
!  Initialisation : G2_PIC(I_PICS)=G1_PIC(I_PICS)
!                    K2_PIC(JD,JF)=K1_PIC(JD,JF)
!                    SYSPI2(2,I_PICS)=SYSPI2(1,I_PICS)
!
!GROUPEMENT DES PICS DE HOULE : critere 1
!                Nouveau K2_PIC(JD,JF)
!                Nouveau SYSPI2(2,I_PICS)
!               Nouveau M2_PIC(I_PICS) 
!
!               option realisee : on n'affiche pas les resultats intermediaires du CR1 et on se contente des resultats du step 3 CR2.
!               Calcul de NPICSW : nombre de pic de houle
!
! GROUPEMENT DES PICS DE MER DE VENT
!                   Dans cette etape, les systemes de mer de vent sont regroupes en un unique systeme de mer de vent
!                        G2_PIC(mer de vent)=G2_PIC(NPICSW+1)
!                   M2_PIC(mer de vent)=M2_PIC(NPICSW+1)
!                       Introduction de G_PIWS(1)= calcule a partir de G1_PICS
!                              M0_NWS(1)= variances calculee a partir de M1_PICS
!                               K2_PIC(JD,JF)=NPICSW+1
!
!   STEP 3 - critere 2  
!
! Initialisation :  M3_PIC(I_PICS)=M2_PIC(I_PICS)
!                 G3_PIC(I_PICS)=G2_PIC(I_PICS)
!                 SYSPI2(4,I_PICS)=SYSPI2(3,I_PICS)
!GROUPEMENT DES CRITERE DE HOULE : critere 2
!
!                        Nouveau SYSPI2(4,I_PICS), K3_PIC(JD,JF), NPICSW
!                   Nouveau G3_PICS(I) 
!                    G3_PIC(NPICSW+1)=G_PIWS(1)  pour la mer de vent, et annulation des valeurs de Syspi2(3,I) et G3_PIC(I) pour les pics non inclus a un systeme a partir des numeros (NPISW+2)
!
!
! STEP 4 : Suppression des pics de trop faible variance totale
!
! Initialisation : M0_NSW(I_PICS)=0
!                G4_PIC(I_PICS)=G3_PIC(I_PICS)
!                SYSPI2(4,I_PICS) =0
!                 G_PISW(I_PICS)=0   
!                   K4_PIC(JD,JF)=K3_PIC(JD,JF)
! Remarque :  les valeurs restent nulles si le pic a une variance trop faible.
!
! Meme travail avec la mer de vent 
! si la mer de vent est supprime, les variables  (G,K,M) sont nulles
! si la mer de vent est conservee: syspi2(4,I)=-99 
!
!
!     ==================================================================
!     2. Declaration des variables
!     ==================================================================

       IMPLICIT NONE   

!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER N_PICS, NBDIR, NFREQ, NPOIN
      DOUBLE PRECISION,INTENT(IN) :: SPE3D(NPOIN,NBDIR,NFREQ),
     &     FREQ(NFREQ), TETA(NBDIR), DFREQ(NFREQ)
      DOUBLE PRECISION, INTENT(IN) :: UV(NPOIN), VV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: HM0_SYS(5,NPOIN),
     &     TP_SYS(5,NPOIN), TMOY_SYS(5,NPOIN), DMOY_SYS(5,NPOIN)
      LOGICAL,INTENT(IN) :: VENT
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER   NPICSW, NPICWS, J,  N_SEQ
      INTEGER   JD    , JF    ,  K     , KK  , JDD, 
     &          I_PICS, JF_PIC, JD_PIC , C_PICS,
     &          LEPIC , JFF, COMPT,   JFF_A, JFF_B, IH, IAUX
      INTEGER   KKA   , JF_A  , JD_A  , KKB , JF_B , JD_B ,
     &          JD_V  , JF_V  , GR_A  , IA
      INTEGER   JD_MAX,JF_MAX, IPIC
      INTEGER   SP_A, SP_B, NTMES, IP, ABSENT, NPICSMAX
      LOGICAL   DEJAVU, COMBINE, FIRST, IMPR
      DOUBLE PRECISION    SP_MAX, SP_VOI, COSDEL, FREMIN, FCO, 
     &          FSI, VAR, FX_B  , FY_B  , FX_B2, FY_B2, DELTF2,
     &          FP, AUX1  , DEUPI, PI, AUX2, Sdfdt

      INTEGER IND
      DOUBLE PRECISION SP_MIN, KSIMIN, PICMIN, C
      DOUBLE PRECISION M_TOT, M0, SPEMAX, GRAVIT
      DOUBLE PRECISION DTETA, SPEENLEVE
      DOUBLE PRECISION VITU10, TETU10

!.....2.1 Constantes generales du calcul  
!     """"""""""""""""""""""""""""""""""
      COMBINE=.FALSE.
      FIRST= .TRUE.
      IMPR= .FALSE.
      PI    =4.0*ATAN(1.0)
      DEUPI =2.0*PI
      GRAVIT=9.81
      NTMES = 6
      DTETA = DEUPI/NBDIR
c$$$      WSCOEF=1.5
c$$$      KAPPA=0.4
c$$$      COEF_A = 0.0000003
c$$$      COEF_B = 0.00020
c$$$      KSI = 0.65 
      ABSENT = 0
      NPICSMAX=0
      DO IP=1,NPOIN
        DO IPIC=1,NM_PIC
          G_PISW(IPIC)=0
          G_PIWS(IPIC)=0
        ENDDO
!     ==================================================================
!     ******************************************************************
!     3. SETP 1 : PEAK ISOLATION
!     ******************************************************************
!     ==================================================================
!     ------------------------------------------------------------------
!.....3.1. Initialisation du tableau donnant les voisins de chaque point
!     ------------------------------------------------------------------
!      3.2 : Detection des maximum locaux du spectre:
!      """"""""""""""""""""""""""""""""""""""""""""""
!.....Pour chaque noeud du maillage spectro-angulaire, recherche du
!.....noeud voisin vers lequel la pente est la plus grande (steepest
!.....ascent). C'est l'indice 1D du voisin qui est stocke dans un
!.....tableau de dimension 2, appele K_STAS(JD,JF).
!     ------------------------------------------------------------------
      speenleve=0.0001  
      DO JF=1,NFREQ
        DO JD=1,NBDIR
          IF (SPE3D(IP,JD,JF).LE.0.00015) THEN
            speenleve = speenleve +SPE3D(IP,JD,JF)*DFREQ(JF)*DTETA
            JD_VOI(9,(JF-1)*NBDIR+JD)=0     
            JF_VOI(9,(JF-1)*NBDIR+JD)=0  
          ENDIF
        ENDDO
      ENDDO
      DO JF=1,NFREQ
        DO JD=1,NBDIR
          K=(JF-1)*NBDIR+JD       
          SP_MAX=SPE3D(IP, JD, JF) ! SPE3D contient les valeurs du spectre    
!Par defaut, le point considere de la boucle est un max local nomme SP_max
          K_STAS(JD,JF)=K         
          DO J=1,9   
            IF ((JD_VOI(J,K).GT.0).AND.(JF_VOI(J,K).GT.0)) THEN 
              KK=(JF_VOI(J,K)-1)*NBDIR + JD_VOI(J,K)
              SP_VOI=SPE3D(IP, JD_VOI(J,K), JF_VOI(J,K))
!.....La valeur du spectre du Jeme voisin de (JD,JF)est attribue a SP_VOI
!.....Si sa valeur est plus grande que le point considere, un nouveau max 
!     local est defini
!.....SP_MAX et K_STAS contient l indice de ce voisin et la boucle autour
!des 8 voisins continue jusqu'a definir le plus grand
              IF (SP_VOI.GT.SP_MAX) THEN 
                SP_MAX=SP_VOI  
                K_STAS(JD,JF)=KK  
!.....L'indice kk du voisin correspondant a un max parmi les voisins de Jd,Jf 
!est stocke dans K_stas
              ENDIF
            ENDIF
          ENDDO
!.....Chaque point (jf,jd) est compare a l'ensemble de ses voisins , 
!.....puis on passe au point suivant
        ENDDO
      ENDDO 
!     ------------------------------------------------------------------
!     Resultats : K_STAS(jd,jf) pointe vers l'indice 1D du voisin de 
!     """"""""""" plus grande variance (qui peut etre lui meme)
!     ------------------------------------------------------------------

 
!      3.3. Creation des systemes de vagues "autour" de chaque pic local
!      """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
      DO JF=1,NFREQ  ! initialisation des variables Ki_PIC permettant de stocker
        DO JD=1,NBDIR  ! le numero des systemes auxquels chaque noeud correspond         
          K0_PIC(JD,JF)=0 ! chaque Ki correspond a une etape
          K1_PIC(JD,JF)=0
          K2_PIC(JD,JF)=0
          K3_PIC(JD,JF)=0
          K4_PIC(JD,JF)=0
          K5_PIC(JD,JF)=0
          K6_PIC(JD,JF)=0
        END DO
      END DO

      DO JF=1,NFREQ
        DO JD=1,NBDIR           
          IF (JD_VOI(9,((JF-1)*NBDIR +JD)).GT.0.AND.
     &    JF_VOI(9,((JF-1)*NBDIR + JD)).GT.0) THEN 
            K0_PIC(JD,JF)=0   ! Par defaut, le point considere n'est pas un pic 
            K=(JF-1)*NBDIR+JD 
!           KK = indice 1D du point voisin de jd,jf, le plus grand (ou lui meme)
            KK=K_STAS(JD,JF) 
  100       CONTINUE
            IF (KK.EQ.K) THEN  !Test si on est a un maximum local ou pas si kk >= k
! jd,jf est plus grand que ses voisins (max local)=>  l'indice 1D du max local est stocke dans k0_pic(jd,jf)
              K0_PIC(JD,JF)=KK   
            ELSE ! sinon, on passe sur le point voisin de steepest ascent et
              K=KK  ! l'indice 1D du plus grand voisin de K lui est attribue 
              KK=K_STAS(JD_VOI(9,K),JF_VOI(9,K))   
              GOTO 100
            ENDIF
! => translation vers le voisin le plus grand tant que le max local n'est pas defini
          ENDIF  
        ENDDO
      ENDDO

!     ------------------------------------------------------------------
!     Resultats : K0_PIC(JD,JF) est un vecteur ou chaque point (jd,jf)
!     """"""""""" renvoie l'indice 1D du max local vers lequel il tend
!     ------------------------------------------------------------------

!.....3.4. Comptage du nombre de pics idendifies.
!      """"""""""""""""""""""""""""""""""""""""""
!      Le vecteur entier G0_PIC(i) contient l'indice 1D du noeud de la 
!      grille spectro-angulaire ou se trouve la valeur maximum du pic numerote i.
!      Attention: le tableau 2D K0_PIC(jd,jf) est ici modifie pour contenir
!      le numero du pic auquel appartient le point(jd,jf).
!     ------------------------------------------------------------------

!   Variable de verification : N_COMP
!   """"""""""""""""""""""""""""""""""
!   => permet de compter le nombre de valeur (jd,jf) relative a chaque systeme
!   de vagues
      DO I_PICS=1,NM_PIC
        N_COMP(I_PICS)=0
      ENDDO

      N_PICS=0    
      DO JF=1,NFREQ
        DO JD=1,NBDIR
          IF (JD_VOI(9,((JF-1)*NBDIR +JD)).GT.0.AND.
     &    JF_VOI(9,((JF-1)*NBDIR + JD)).GT.0) THEN 
            KK=K0_PIC(JD,JF)  ! indice du pic local vers lequel tend (jd,jf)
            DEJAVU=.FALSE.
            DO I_PICS=1,N_PICS 
! A la 1ere iteration N_PICS=0. => directement IF (.NOT.DEAJVU)
              IF (KK.EQ.G0_PIC(I_PICS)) THEN  
                DEJAVU=.TRUE.
                LEPIC=I_PICS         
              ENDIF
            ENDDO
            IF (.NOT.DEJAVU) THEN 
              N_PICS=N_PICS+1
              G0_PIC(I_PICS)=KK  ! indice 1D du pic local du systeme I_PICS 
              LEPIC=N_PICS   ! numero du pic
            ENDIF
            K0_PIC(JD,JF)=LEPIC ! prend la valeur du Neme pic pour chaq(jd,jf)
            N_COMP(LEPIC)=N_COMP(LEPIC)+1 ! compte le nombre de couple (jd,jf) par pic
          ENDIF
        ENDDO
      ENDDO
 
! FACULTATIF : calcul de N_COMP
!     ------------------------------------------------------------------
!     Resultats : G0_PIC(i) = indice 1D du pic i 
!     """"""""""  N_PICS : nombre de pics identifies     
!                 N_COMP(i) : variable de verification : nombre de noeuds par systeme
!        =>  L'ordre actuel des pics est l'ordre de detection des max locaux
!     ------------------------------------------------------------------
!
!.....3.5. Ecriture des resultats dans le fichier intermediaire *.mes : 
!      """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
!      WRITE(NTMES,*)' - Sequence numero',N_SEQ
!      WRITE(NTMES,*)'""""""""""""""""""""""""""""""""'
!        WRITE(NTMES,1001) N_PICS
      IF (IMPR) THEN
        WRITE(NTMES,1001) N_PICS
 1001 FORMAT('- SEPIX_Step 1: nb de pics identifies................',I6) 
        WRITE(NTMES,*) 'tous les pics initiaux ont pour caracteristiques
     & selon l ordre de detection : '
        DO I_PICS=1,N_PICS
          KK=G0_PIC(I_PICS)      
          JF_PIC=JF_VOI(9,KK)        
          JD_PIC=JD_VOI(9,KK)
          WRITE(NTMES,1003) I_PICS, FREQ(JF_PIC), TETA(JD_PIC),
     &    G0_PIC(K0_PIC(JD_PIC,JF_PIC)),K0_PIC(JD_PIC,JF_PIC),
     &    SPE3D(IP, JD_PIC, JF_PIC),N_COMP(I_PICS)
 1003 FORMAT('=> pic',I4,' de freq=',F10.4,' Hz de direc =',F8.1,
     &' rad d indice=',I4,' d ordre ini',I4, ' de variance poncuelle'
     &,F10.4,'m2/Hz/rad contient',I6,' valeurs')
        ENDDO
      ENDIF


!......3.6. Reclassement des systemes de houle pour qu'ils soient  
!       ordonnes selon l indice croissant et non selon l'ordre de detection
!      """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
      DO I_PICS=1,N_PICS
        G_BETA(I_PICS)=G0_PIC(I_PICS)
        M0_PIC(I_PICS)=0  !Initialisation du calcul de variance 
      ENDDO
      COMPT=0
      DO I_PICS=1,N_PICS
        COMPT=COMPT+1
        DO J=I_PICS,N_PICS
          IF (G_BETA(I_PICS).LT.G_BETA(J)) THEN
            G1_PIC(COMPT)=G_BETA(I_PICS)   
          ELSE
            G1_PIC(COMPT)=G_BETA(J)
            G_BETA(J)=G_BETA(I_PICS)
          ENDIF
          G_BETA(COMPT)=G1_PIC(COMPT)
        ENDDO
      ENDDO
!.... Dans cette boucle :
!............- G1 reste dans l'ordre des indice KK croissante
!............- G0 conserve l'ordre de detection des pics
!............- K1 modifie pour correspondre a G1 >  ordre des indice KK croissante
!............- K0 correspond a G0 et conserve l'ordre de detection 


!FACULTATIF  - DEBUT (calcul de la variance des systemes et Hs)
      DO I_PICS=1,N_PICS
        KK=G1_PIC(I_PICS)       
        JF_PIC=JF_VOI(9,KK)        
        JD_PIC=JD_VOI(9,KK)     
        COMPT=0
        VAR=0.D0
        DO JD=1,NBDIR
          DO JF=1,NFREQ
            IF (K0_PIC(JD,JF).EQ.K0_PIC(JD_PIC,JF_PIC)) THEN
              COMPT=COMPT+1
              K1_PIC(JD,JF)=I_PICS
              VAR=VAR+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA
            ENDIF
          ENDDO
        ENDDO
        N_COMP(I_PICS)=COMPT
        M0_PIC(I_PICS)=VAR  
      ENDDO
      IF (N_PICS.EQ.0) THEN
        ABSENT = ABSENT + 1 
        DO JF=1,NFREQ
          DO JD=1,NBDIR
            JD_VOI(9,(JF-1)*NBDIR+JD)=JD
            JF_VOI(9,(JF-1)*NBDIR+JD)=JF
          ENDDO
        ENDDO
        CYCLE
      ENDIF
!.....Calcul des Hs
      DO I_PICS=1,N_PICS
        HS(I_PICS)=4*(M0_PIC(I_PICS)**0.5)
      ENDDO
!.....Calcul total de variance du spectre.
      M_TOT=0
      DO I_PICS=1, N_PICS
        M_TOT=M_TOT+M0_PIC(I_PICS)
      ENDDO
      HS_TOT=4*(M_TOT**0.5)
!     Calculs des parametres globaux du spectre
      SPEMAX=0.
      VAR=0.D0
      AUX1=0.D0
      AUX2=0.D0
      FCO=0.D0
      FSI=0.D0
      DO JD=1,NBDIR
        DO JF=1,NFREQ
          VAR=VAR+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA
          AUX1=AUX1+SPE3D(IP, JD, JF)*FREQ(JF)*DFREQ(JF)*DTETA
          AUX2=AUX2+((SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA)
     &         /FREQ(JF))
          FCO=FCO+(SPE3D(IP, JD, JF)*COS(TETA(JD))*DFREQ(JF)*
     &         DTETA)
          FSI=FSI+(SPE3D(IP, JD, JF)*SIN(TETA(JD))*DFREQ(JF)*
     &         DTETA)  
          IF (SPE3D(IP, JD, JF).GT.SPEMAX) THEN
            SPEMAX=SPE3D(IP, JD,JF)
            JD_MAX=JD
            JF_MAX=JF
          ENDIF
        ENDDO
      ENDDO
!      WRITE(*,*) 'SPEMAX',SPEMAX
      IF (SPEMAX.EQ.0.D0) THEN
        WRITE(*,*) 'PAS D ENERGIE'
        DO JF=1,NFREQ
          DO JD=1,NBDIR
            JD_VOI(9,(JF-1)*NBDIR+JD)=JD
            JF_VOI(9,(JF-1)*NBDIR+JD)=JF
          ENDDO
        ENDDO
        CYCLE
      ENDIF
!      IF (abs(AUX-M_TOT).GT.0.0001) THEN
      IF (abs(VAR-M_TOT).GT.speenleve) THEN
        print *,'Warning :', N_PICS
        print *,'error in the wave energy computation - step 1'
        print *,VAR
        print *,M_TOT
        
!        STOP
      ENDIF
      HS_TOT=4*(VAR**0.5)
      FPICTO=FREQ(JF_MAX)
      TPICTO=1./FREQ(JF_MAX)
      DPICTO=TETA(JD_MAX)
      TM01TO=VAR/AUX1
      TETATO=(FSI/VAR)/(FCO/VAR)
      TETATO=atan(TETATO)
      IF (TETATO.LT.0) THEN
        TETATO=TETATO+DEUPI
      ENDIF

      IF (IMPR) THEN
        WRITE(NTMES,1024)M_TOT,HS_TOT
        WRITE(NTMES,*)'Caracteristiques des pics detectes, ordre indice 
     &  1D croissant'
        DO I_PICS=1,N_PICS
          KK=G1_PIC(I_PICS)      
          JF_PIC=JF_VOI(9,KK)     
          JD_PIC=JD_VOI(9,KK)
          WRITE(NTMES,1303)K1_PIC(JD_PIC,JF_PIC),FREQ(JF_PIC),
     &    TETA(JD_PIC),G1_PIC(I_PICS),K0_PIC(JD_PIC,JF_PIC),
     &         SPE3D(IP, JD_PIC, JF_PIC),M0_PIC(I_PICS), HS(I_PICS),
     &         N_COMP(I_PICS)
        ENDDO 
      ENDIF 
! FACULTATIF - FIN (calcul de la variance des systemes et Hs)
 1024 FORMAT('Pour info : Variance totale du spectre:',F10.5,' m2 et  
     &hauteur significative associee',F8.4,' m') 
 1303 FORMAT('=> pic',I3,' de freq=',F10.4,' Hz de direc =',F7.1,
     &' rad d indice=',I5,' d ordre ini',I3,
     & ' de variance locale',F10.4,' m2/Hz/rad et de variance totale'
     & ,F9.4,' M2 et hauteur',F8.3,' m contient',I6,' valeurs')


!     ==================================================================
!     ******************************************************************
!     4. SETP 2: IDENTIFY AND COMBINE WIND SEA PEAKS
!     ******************************************************************
!     ==================================================================
!     ------------------------------------------------------------------
!.....Detection des partitions de type "mer de vent"
!.....NB: cela suppose que la vitesse et la direction du vent soient
!.....    connues. Il y a un parametre WSCOEF (= le 1.5 dans (5))
!     ------------------------------------------------------------------
      IF (VENT) THEN 
        VITU10 = SQRT(UV(IP)**2+VV(IP)**2)
        TETU10 = ATAN2(UV(IP),VV(IP))
      ELSE
        VITU10 = 0
        TETU10 = 0
      ENDIF
!      WRITE(6,*) '--------------STEP2----------------'
!      WRITE(6,1002) VITU10,TETU10
! 1002 FORMAT('- SEPIX_Step 2: Identification mer de vent pour le vent'/
!     &       '  local U10 = ',F10.3,' m/s et direction = ',F10.3,' rad')

      IF (IMPR) THEN
        WRITE(NTMES,*)''
        WRITE(NTMES,*)'SPEPIX_Step 2 : identification de la mer de vent'
        WRITE(NTMES,*)'""""""""""""""""""""""""""""""""""""""""""""""""'
      ENDIF

!      4.0 Initialisation :
!      """""""""""""""""""
      NPICWS=0 !  nombre de pic caracteristique de la mer de vent."Wind Sea"
!.....Introduction de vecteur SYSPI2(i,I_PICS) qui permet la differentiation 
!     entre les systemes de vagues:
!      SYSPI2(1,I_PICS) correspond aux resultats de l'etape 2 :
!         >> -99 pour un pic non affecte 
!         >> 0 pour la mer de vent 
!         >>  N pour le Neme pic de houle

!      4.1 Detection des pics de mer de vent . Verification de l'equation 5
!      """""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""" 
      DO I_PICS=1,N_PICS  
!  Ordre des systemes de vagues : leur indice croissant
        SYSPI2(1,I_PICS)=-99  ! initialisation
        KK=G1_PIC(I_PICS)      
        JF_PIC=JF_VOI(9,KK)       
        JD_PIC=JD_VOI(9,KK)     
        COSDEL=WSCOEF*VITU10*ABS(COS((TETA(JD_PIC)-TETU10)))
!.......equation 4 de Hansen & Philips
!       calcul d'angle entre la direction du pic de vagues (JD_Pic) et du vent 
!       tetu10 entre 0 et Pi/2 rad
        IF (COSDEL.GT.1.D-10) THEN 
          FREMIN=GRAVIT/DEUPI/COSDEL  ! equation 5 : calcul de la frequence minimum
          IF (FREQ(JF_PIC).GE.FREMIN) THEN 
            NPICWS=NPICWS+1   
            SYSPI2(1,I_PICS)=0  
          ENDIF              
        ENDIF
      ENDDO

!      4.2 Par defaut, les pics restants sont des pics de houle :
!      """""""""""""""""""""""""""""""""""""""""""""""""""""""
      NPICSW=N_PICS-NPICWS
 1033 FORMAT('le spectre contient',I3,' pics de mer du
     & vent et',I3,' pics de houle')
 1333 FORMAT('=> pic',I4,' de freq=',F10.4,' Hz de direc =',F10.1,
     &' rad d indice=',I4,' de variance poncuelle'
     &,F10.4,'m2/Hz/rad')

      IF (IMPR) THEN
        WRITE(NTMES,1033)NPICWS,NPICSW
        WRITE(NTMES,*)'les pics de houle ont pour caracteristiques :'
        DO I_PICS=1,N_PICS
          KK=G1_PIC(I_PICS)      
          JF_PIC=JF_VOI(9,KK)        
          JD_PIC=JD_VOI(9,KK)
          IF (SYSPI2(1,I_PICS).LT.0) then
            WRITE(NTMES,1333) K1_PIC(JD_PIC,JF_PIC),FREQ(JF_PIC),
     &      TETA(JD_PIC),G1_PIC(I_PICS),SPE3D(IP, JD_PIC, JF_PIC)
          ENDIF
        ENDDO
        WRITE(NTMES,*)'les pics de mer de vent ont pour 
     &  caracteristiques:'
        DO I_PICS=1,N_PICS
          KK=G1_PIC(I_PICS)      
          JF_PIC=JF_VOI(9,KK)        
          JD_PIC=JD_VOI(9,KK)
          IF (SYSPI2(1,I_PICS).EQ.0) then
            WRITE(NTMES,1333) K1_PIC(JD_PIC,JF_PIC),FREQ(JF_PIC),
     &      TETA(JD_PIC),G1_PIC(I_PICS),SPE3D(IP, JD_PIC, JF_PIC)
          ENDIF 
        ENDDO
      ENDIF   ! IMPR


!     ==================================================================
!     ******************************************************************
!     5. SETP 3: COMBINATION OF SWELL SYSTEMS - CRITERION 1
!     ******************************************************************
!     ==================================================================
!      WRITE(6,*)  '===================================================='
!      WRITE(6,*)  '===========>  STEP 3 - critere 1  < ================'
!      WRITE(6,*)  '===================================================='
!      WRITE(NTMES,*)''
!      WRITE(NTMES,*) '- SPEPIX_Step 3 - combinaison des pics critere 1'
!      WRITE(NTMES,*) '"""""""""""""""""""""""""""""""""""""""""""""""""'

!      5.0. Initialisataion : 
!      """""""""""""""""""""""
      DO I_PICS=1,N_PICS
        M1_PIC(I_PICS)=0  
        M2_PIC(I_PICS)=0
        N_COMP(I_PICS)=0
        G2_PIC(I_PICS)=G1_PIC(I_PICS)
        SYSPI2(2,I_PICS)=SYSPI2(1,I_PICS)
      ENDDO
      DO JF=1,NFREQ
        DO JD=1,NBDIR 
          K2_PIC(JD,JF)=K1_PIC(JD,JF)   
        ENDDO
      ENDDO
!
!      5.1.Calculs preliminaires permettant de definir :
!        >> la distance entre deux pics
!        >> l'etalement
!      """"""""""""""""""""""""""""""""""""""""""""""""
      DO I_PICS=1,N_PICS
        KK=G1_PIC(I_PICS)   
        JF_PIC=JF_VOI(9,KK)           
        JD_PIC=JD_VOI(9,KK)
!.......Coordonnees du pic          ! equation 6
        FPX(I_PICS)=FREQ(JF_PIC)*COS(TETA(JD_PIC))  
        FPY(I_PICS)=FREQ(JF_PIC)*SIN(TETA(JD_PIC))
!.......Etalement du pic
        M0   =0.D0
        FX_B =0.D0
        FY_B =0.D0
        FX_B2=0.D0
        FY_B2=0.D0
        VAR  =0.D0
        COMPT=0
        DO JF=1,NFREQ
          DO JD=1,NBDIR 
!         K1_pic=numero du pic auquel (jd,jf) est rattache
!         condition equivalente:
            IF (K1_PIC(JD,JF).EQ.I_PICS) THEN 
              COMPT=COMPT+1
              VAR=SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA 
              FCO=FREQ(JF)*COS(TETA(JD))
              FSI=FREQ(JF)*SIN(TETA(JD))
              M0=M0+VAR        
              FX_B =FX_B +VAR*FCO  
              FY_B =FY_B +VAR*FSI
              FX_B2=FX_B2+VAR*FCO**2 
              FY_B2=FY_B2+VAR*FSI**2    
            ENDIF
          ENDDO  
        ENDDO     
        FX_BI(I_PICS) = FX_B
        FY_BI(I_PICS) = FY_B
        FX_B2I(I_PICS) = FX_B2
        FY_B2I(I_PICS) = FY_B2
        N_COMP(I_PICS)= COMPT  ! nombre de composant d un pic
        M1_PIC(I_PICS)=M0  ! variance totale (meme calcule que dans l'etape 1)
      ENDDO
!
!     Verification que le calcul de la variance est identique dans les etapes 1 et 3.
      DO I_PICS=1,N_PICS
        IF (abs(M0_PIC(I_PICS)-M1_PIC(I_PICS)).GT.0.0001) THEN
          WRITE(6,*)'WARNING:'
          WRITE(6,*)'Error in the wave energy computation - step 3.1'
          STOP
        ENDIF
      ENDDO

      DO I_PICS=1,N_PICS
        FX_BI(I_PICS) =FX_BI(I_PICS)/M_TOT 
        FY_BI(I_PICS) =FY_BI(I_PICS)/M_TOT 
        FX_B2I(I_PICS)=FX_B2I(I_PICS)/M_TOT
        FY_B2I(I_PICS)=FY_B2I(I_PICS)/M_TOT
        DELF2B(I_PICS)= FX_B2I(I_PICS) - FX_BI(I_PICS)**2  + 
     &  FY_B2I(I_PICS) - FY_BI(I_PICS)**2 ! equation 7
      ENDDO


!     ------------------------------------------------------------------
!     5.2. Combinaison des systemes de houle : (classement par les frequences les plus basses)
!     """""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
!     ------------------------------------------------------------------
      COMPT=0 ! Compteur du nombre de systeme de houle
      j=0 

!.....Recherche du pic non deja affecte a un systeme de houle 
!     Rappel : syspi2(2,I) a pour valeur : -99 => HOULE   et 0 =>  MER DE VENT
  200 CONTINUE
      IAUX=NBDIR*NFREQ  ! initialisation d'IAUX comme plus grand indice. 
      LEPIC=0
      DO I_PICS=1,N_PICS 
!     au 2eme passage de la ligne "200 CONTINUE", les pics affectes a un systeme de houle ont un syspic positif
        IF (SYSPI2(2,I_PICS).LT.0) THEN 
!       IAUX permet d'extraire la valeur de LEPIC comme etant le pic dont l'indice est le plus faible, pas encore affecte a un systeme de houle
          IF (G1_PIC(I_PICS).LT.IAUX) THEN  
            IAUX=G1_PIC(I_PICS) 
            LEPIC=I_PICS
          ENDIF
        ENDIF
      ENDDO

!.....des qu'un systeme de houle est traite : IAUX >> indice du systeme traite  (non utilise)
!                                            LEPIC >> numero du systeme traite
!.....Cette premiere boucle, permet de definir LEPIC de 1 a N_PICS, puis,
!     pour chaque LEPIC (correspondant a de la houle) la boucle ci dessous est engendree :
!     elle permet de comparer les I_PICS et LEPIC, et verifier s'ils appartiennent au meme systeme de houle.
!........................................................................................................................
  
      IF (LEPIC.EQ.0) GOTO 300
! Si  cette condition est vrai au 1er passage : cela signifie que tous les systemes correspondent a la mer de vent (rare)
!.....Sinon, cela signifie que tous les systemes de houle ont ete traites => sortie
! Cette suppression n'est pas encore realise, > on conserver les deux ecritures pour l'instant.
      COMPT=COMPT+1
      SYSPI2(2,LEPIC)=COMPT !LEPIC >> numero du systeme en cours de traitement
      NPICSW=COMPT
!      syspic( 1er pic de houle reconnu) = 1er
!      syspic( 2eme pic de houle reconnu) = 2.
!     On regarde tous les pics non affectes pour voir si on peut les
!     considerer comme faisant partie de ce systeme.

      IF (IMPR) THEN
        WRITE(NTMES,1025)LEPIC,SYSPI2(2,LEPIC)
!       Le pic de houle LEPIC appartient a syspic(lepic)
      ENDIF


      JFF=1
      DO I_PICS=1,N_PICS
        IF (IMPR) THEN 
          WRITE(NTMES,*)' systeme du pic',I_PICS,':',SYSPI2(2,I_PICS)
        ENDIF
!    >> les systemes traites ont un syspic superieur a 0, ceci permet de ne pas recomparer le meme systeme (I_PICS different de 0)
        IF (SYSPI2(2,I_PICS).LT.0) THEN   
          DELTF2=(FPX(LEPIC)-FPX(I_PICS))**2+(FPY(LEPIC)-FPY(I_PICS))**2   !eq 6
          IH=0
          IF ((DELTF2.LE.KAPPA*DELF2B(LEPIC )).OR.  
     &        (DELTF2.LE.KAPPA*DELF2B(I_PICS))) THEN         ! equation 9
            SYSPI2(2,I_PICS)=SYSPI2(2,LEPIC)
            IF (IMPR) THEN
              WRITE(NTMES,*)'nouveau pic',I_PICS,' inclut le systeme ',
     &       'precedent',SYSPI2(2,I_PICS)
            ENDIF
 !          affectation des noeuds du systeme combine a leur nouveau systeme 
            DO JF=1,NFREQ
              DO JD=1,NBDIR 
                IF (K1_PIC(JD,JF).EQ.I_PICS) THEN 
                  K2_PIC(JD,JF)=SYSPI2(2,LEPIC)
!-----------------------------------------------------------------------------------------------------
! IMPORTANT : SEUL les noeuds du systeme I_PICS qui ont ete combine avec "LEPIC" ont un K2 modifie!!!!!
!                   Leur K2  = nouveau systeme vers lequel ils tendent
!        Ainsi " LEPIC" correspond au systeme de reference ( le 1er entre LEPIC et I_PICS a avoir ete
!        affecte a un systeme de houle
!-----------------------------------------------------------------------------------------------------
                  IH=IH+1
                ENDIF
              ENDDO
            ENDDO
            N_COMP(I_PICS)= IH 
            IF (IMPR) THEN
              WRITE(NTMES,*)I_PICS,'Nombre de noeuds supplementaires',
     &        ' inclus',N_COMP(I_PICS)
            ENDIF
            KK=G1_PIC(I_PICS)  
            JF_PIC=JF_VOI(9,KK)
            JD_PIC=JD_VOI(9,KK)
            KKA=G1_PIC(LEPIC)
            JF_A=JF_VOI(9,KKA)
            JD_A=JD_VOI(9,KKA)
            IF ((SPE3D(IP, JD_PIC, JF_PIC)).GE.(SPE3D(IP, JD_A,JF_A)))
     &           THEN           ! COMPARASON DES PICS A L ETAPE 2
              G2_PIC(SYSPI2(2,I_PICS))=G1_PIC(I_PICS) 
! L indice du pic de variance local la plus forte est conserve.
! IMPORTANT : SEUL L INDICE G2 d'un pic combine "I_PICS" a un pic precedent "LEPIC" est modifie
!-----------------------------------------------------------------------------------------------
            ELSEIF ((SPE3D(IP, JD_PIC, JF_PIC)).LT.
     &              (SPE3D(IP, JD_A,   JF_A))) THEN
              G2_PIC(SYSPI2(2,I_PICS))=G1_PIC(LEPIC) 
           ENDIF    
           JFF=JFF+1
         ELSE
!"""""""" IL ne se passe rien si le pic de houle I_PICS n'est pas combine au pic LEPIC
         ENDIF
!"""""""""""""""""" FIN DE LA COMBINAISON
        ENDIF 
      ENDDO
 1025 FORMAT('le pic de houle',I3,' appartient au systeme',I3)
!.... la boucle est reitere pour verifier s'il existe un autre pic de houle non-affecte,
      GOTO 200      
  300 CONTINUE

!-----------------------------------------------------------------------------------------------
!     Resultats : >> le syspi2(2,I_PICS initial) = systeme auquel le pic appartient selon lordre 
!     """"""""""   des pics combines >> on ne touche plus a syspi2(2,I_PICS) 
!                 >> G2 : resultats intermediaires, nouvelles ordre ci-dessous (5.3).
!-----------------------------------------------------------------------------------------------

!      5.3. Nouveau classement des K2_PIC, G2_PIC, M2_PIC et SYSPI2(3,I_PICS) 
!      """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
!     => Pour les systemes de HOULE, apres combinaison selon le critere 1
      IA=1
      DO C_PICS=1,N_PICS
        COMBINE=.FALSE.
        IF (SYSPI2(2,C_PICS).GT.0) THEN ! systemes de houle
          KK=G2_PIC(C_PICS)
          IH=0
          VAR=0.D0
          DO JF=1,NFREQ
            DO JD=1,NBDIR ! K_pics=numero du pic auquel (jd,jf) est rattache
              IF (K2_PIC(JD,JF).EQ.C_PICS) THEN 
                VAR=VAR+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA 
                IH=IH+1
                K2_PIC(JD,JF)=IA        
                COMBINE=.TRUE.  
              ENDIF
            ENDDO
          ENDDO
          M2_PIC(IA)=VAR
          N_COMP(IA)=IH
          G2_PIC(IA)=KK
          syspi2(3,IA)=IA
          IF (COMBINE) THEN
            IA=IA+1
            COMBINE=.FALSE.
          ENDIF
        ENDIF
      ENDDO

!     => Pour le systeme de MER DE VENT, apres combinaison selon le critere 1
      AUX1=0.D0
      J=0
      FIRST=.TRUE.
      DO I_PICS=1,N_PICS
        KK=G1_PIC(I_PICS) !G1 important car G2 des pics de houle a deja ete modifie.
        JF_PIC=JF_VOI(9,KK)
        JD_PIC=JD_VOI(9,KK)
        IF (SYSPI2(2,I_PICS).EQ.0) THEN ! mer de vent > calcul d energie
          IF (IMPR) THEN
            WRITE(NTMES,1037)I_PICS
          ENDIF
          IF (FIRST) THEN
            JDD=JD_PIC
            JFF=JF_PIC
            FIRST=.FALSE.
            G2_PIC(NPICSW+1)=(JFF-1)*NBDIR+JDD 
          ELSEIF (SPE3D(IP, JD_PIC, JF_PIC).GT.SPE3D(IP, JDD, JFF)) THEN 
            G2_PIC(NPICSW+1)=(JF_PIC-1)*NBDIR+JD_PIC 
            JDD=JD_PIC
            JFF=JF_PIC
          ELSEIF (SPE3D(IP, JDD, JFF).GT.SPE3D(IP, JD_PIC, JF_PIC)) THEN
            G2_PIC(NPICSW+1)=(JFF-1)*NBDIR+JDD 
          ENDIF
          DO JF=1,NFREQ
          DO JD=1,NBDIR 
            IF (K1_PIC(JD,JF).EQ.I_PICS) THEN
            J=J+1
            AUX1=AUX1+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA 
            K2_PIC(JD,JF)=NPICSW+1      
            ENDIF
          ENDDO
        ENDDO
        N_COMP(NPICSW+1)=J
      ENDIF
      ENDDO
      M2_PIC(NPICSW+1)=AUX1 
      syspi2(3,NPICSW+1)=-99

 1037 FORMAT('Le systeme',I3,' de l etape 1 est relatif a un systeme', 
     & 'de mer de vent')
      IF (AUX1.EQ.0.) THEN
        G2_PIC(NPICSW+1)=0
        NPICWS=0
      ELSE
        NPICWS=1
      ENDIF

      G_PIWS(1)=G2_PIC(NPICSW+1) ! nom finale des variables
      M0_NWS(1)=M2_PIC(NPICSW+1)

      IF (IMPR) THEN
        write(NTMES,1138)NPICSW+1,G_PIWS(1),M0_NWS(1),N_COMP(NPICSW+1)
      ENDIF

      DO I_PICS=NPICSW+2,N_PICS ! mise a zero des indices superieurs au nombre de pic.
        G2_PIC(I_PICS)=0
        M2_PIC(I_PICS)=0.
        syspi2(3,I_PICS)=0
        N_COMP(I_PICS)=0
      ENDDO

 1138 FORMAT ('=> pic/systeme',I6,'G2',I6,'M2',F10.6,'N_comp',I6)

!-----------------------------------------------------------------------------------------------
!     Resultats : >> Variables : G2_PIC, M2_PIC, G_PIWS, M0_NSW                                                                
!-----------------------------------------------------------------------------------------------

!.....5.4. Ecriture des resultats dans le fichier intermediaire *.mes : 
!     """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
      IF (IMPR) THEN
        WRITE(NTMES,*)''
        WRITE(NTMES,*) 'Systeme de houle'
        DO I_PICS=1,N_PICS
          IF ((G2_PIC(I_PICS).GT.0).AND.(SYSPI2(3,I_PICS).GT.0)) THEN
            KKA=G2_PIC(I_PICS)
            JF_A=JF_VOI(9,KKA)
            JD_A=JD_VOI(9,KKA)
            WRITE(NTMES,1052)I_PICS,FREQ(JF_A),
     &      TETA(JD_A),G2_PIC(I_PICS),JD_A,JF_A,M2_PIC(I_PICS),
     &      SPE3D(IP, JD_A, JF_A), N_COMP(I_PICS)
           ENDIF
        ENDDO
        WRITE(NTMES,*)''
        WRITE(NTMES,*) 'System de Mer de vent'
        DO I_PICS=1,N_PICS
          IF ((G2_PIC(I_PICS).GT.0).AND.(SYSPI2(3,I_PICS).LT.0)) THEN
            KKA=G2_PIC(I_PICS)
            JF_A=JF_VOI(9,KKA)
            JD_A=JD_VOI(9,KKA)
            WRITE(NTMES,1052)I_PICS,FREQ(JF_A),
     &      TETA(JD_A),G2_PIC(I_PICS),JD_A,JF_A,M2_PIC(I_PICS),
     &      SPE3D(IP, JD_A, JF_A), N_COMP(I_PICS)
          ENDIF
        ENDDO
        WRITE(NTMES,1004) NPICSW
      ENDIF
 1052 FORMAT('=>pic',I3 ,' freq=',F6.4,' Hz dir=',F6.1,' rad',
     & 'd indices',I5,I3,I3,' de variance totale',F8.5,
     & ' m2 et de variance locale',F8.3,' m2/Hz/rad comprenant',I6,
     & ' valeurs')
 1004 FORMAT('- SEPIX_Step 3: nb de systemes de houle identifies',
     & 'au 1 er critere...',I6/)

!     ==================================================================
!     ******************************************************************
!     6. SETP 3: COMBINATION OF SWELL SYSTEMS - CRITERION 2
!     ******************************************************************
!     ==================================================================

!      WRITE(6,*)  '===================================================='
!      WRITE (6,*) '===========>  STEP 3 - critere 2  < ================'
!      WRITE(6,*)  '===================================================='

      IF (IMPR) THEN
        WRITE(NTMES,*)''
        WRITE (NTMES,*)'SPEPIX_Step3 : fusion des pics adjacents
     & (critere 2)'
        WRITE(NTMES,*)'""""""""""""""""""""""""""""""""""""""""""""""""'
        WRITE(NTMES,*)''      
      ENDIF

!      6.0. Initialisation
!      """""""""""""""""""

      DO I_PICS=1,N_PICS
        M3_PIC(I_PICS)=M2_PIC(I_PICS)
        G3_PIC(I_PICS)=G2_PIC(I_PICS)      
        M_BETA(I_PICS)=0.  !  initalisation pour le stoquage de spe3D le plus eleve.
        G_BETA(I_PICS)=0
        SYSPI2(4,I_PICS)=SYSPI2(3,I_PICS)  ! pour la houle syspi2(3,I_PICS) > 0
        N_COMP(I_PICS)=0
        COMB(I_PICS)=0
      ENDDO
      DO JF=1,NFREQ
        DO JD=1,NBDIR 
          K3_PIC(JD,JF)=K2_PIC(JD,JF)
        ENDDO
      ENDDO      
      COMBINE=.FALSE. ! initialisation a chaque sequence
      JDD=0
      JFF=0
      JF=0

!      6.1. Combinaison des pics de houle
!      """""""""""""""""""""""""""""""""""

!     Comparaison de tous les pics 2 a 2. : Definition des caracteristiques
!      des pics "A" (C_PICS) et "B" (J) 
! variance locale, ces coordonnees, systeme d'appartenance.
  

      DO C_PICS=1,N_PICS 
        IF ((G2_PIC(C_PICS).GT.0).AND.(SYSPI2(3,C_PICS).GT.0)) THEN  ! condition de houle 
          KKA=G2_PIC(C_PICS)  
          JF_A=JF_VOI(9,KKA)  
          JD_A=JD_VOI(9,KKA) 
          FIRST=.TRUE.
          DO J=C_PICS+1,N_PICS
            IF (((G2_PIC(J).GT.0).AND.(SYSPI2(3,J).GT.0)).and. ! condition de houle
     &      (J.GT.C_PICS)) THEN
              KKB=G2_PIC(J)  
              JF_B=JF_VOI(9,KKB)           
              JD_B=JD_VOI(9,KKB) 
              JFF_A=0
              JFF_B=0
              JFF=0
              JDD=0
!             Definition de la bande de frequence traitee entre les pics A et B
!            """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
             IF (JF_B.LT.JF_A) THEN 
               JFF_B=JF_A 
               JFF_A=JF_B
             ELSE
               JFF_B=JF_B 
               JFF_A=JF_A
             ENDIF  !>> JFF_A toujours < JFF_B
             IF (SPE3D(IP, JD_A, JF_A).LT.SPE3D(IP, JD_B, JF_B)) THEN 
               PICMIN = SPE3D(IP, JD_A, JF_A) 
             ELSE  
               PICMIN = SPE3D(IP, JD_B, JF_B)
             ENDIF      
!            Parametrisation modifiee pour verifier la capacite du model a traiter la combinaison
!            """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
             KSIMIN=KSI*PICMIN      
!            Idee de la combinaison :    
!           """"""""""""""""""""""""             
! Deux pics sont combines si le point creux entre les deux pics est superieur a ksimin,
! ksimin etant la variance la plus faible des deux pics multiplifee par un parametre
! on regarde tous les spe3D(JD,JF) ou les jd/jf appartiennent a une bande de frequences determinee [JFF_A-JFF_B] 
! et lorsque les points appartiennent a la frontiere entre les deux groupes
!       on regarde les points qui ont les coordonnees intermediaires
              VAR=9999. ! valeur d initialisation, correspondant a une variance maximale     
!            la valeur de A sera la variance la plus basse entre les deux pics
!              >> A est la valeur de sortie de la boucle.
              DO JF=JFF_A,JFF_B   ! Balayage sur la bande de frequence definies par les deux pics. 
                DO JD=1,NBDIR   ! Balayage sans rupture, sur toutes les directions
                  K=(JF-1)*NBDIR+JD 
                  DO COMPT=1,8
                  !condition d existance des voisins
!                 """"""""""""""""""""""""""""""""""""
                    IF ((JD_VOI(COMPT,K).GT.0)
     &                   .AND.(JF_VOI(COMPT,K).GT.0)) THEN 
                      JD_V=JD_VOI(COMPT,K)
                      JF_V=JF_VOI(COMPT,K)      
!                     Verification que les deux systemes traites soient voisins, et qu'on ne regarde pas un 3eme systeme intermediaire.
!                    """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
                      IF ((K2_PIC(JD_V, JF_V).EQ.K2_PIC(JD_B, JF_B).and.
     &                     K2_PIC(JD  , JF  ).EQ.K2_PIC(JD_A, JF_A)).OR.
     &                    (K2_PIC(JD  , JF  ).EQ.K2_PIC(JD_B, JF_B).and.
     &                     K2_PIC(JD_V, JF_V).EQ.K2_PIC(JD_A, JF_A)))
     &                     THEN

! le point qu on regarde JD,JF appartient au pic C et a un voisin qui appartient a un autre systeme que lui (J)
! le point qu on regarde JD,JF appartient au pic J et son voisin appartient au pic C
                        IF (SPE3D(IP, JD_V, JF_V).LT.
     &                      SPE3D(IP, JD, JF)) THEN
                          SP_MIN=SPE3D(IP, JD_V, JF_V)
                        ELSE
                          SP_MIN=SPE3D(IP, JD, JF)
                        ENDIF
                        IF (SP_MIN.LT.VAR) THEN
                          VAR=SP_MIN
!                         VAR prend la valeur de la variance du spectre la plus petite entre deux points K   
!                         et son voisin i separes par la frontiere  entre deux groupes GR_A et GR_B
!                        > le processus est reitere pour connaitre la plus petite variance entre les deux groupes.
                        ENDIF
                      ENDIF
                    ENDIF 
                  ENDDO   
                ENDDO
              ENDDO
!>> de cette boucle sort la variance la plus faible entre les groupes de houle A et B
!>> et le point du spectre correspondant a la variance la plus faible entre les groupes de houle A et B

!--------------------------------------------------------------------------------
!             Condition de combinaison  : 
!-----------------------------------------------------------------------------------
              IF ((VAR.GE.KSIMIN).AND.(VAR.NE.9999)) THEN  
                IF (IMPR) THEN
                  WRITE(NTMES,*)C_PICS,' et',J,' appartiennent au meme', 
     &            'systeme de houle'
                ENDIF
                COMBINE=.TRUE.
!  CAS de REECRITURE - si les deux pics sont deja associe a un systeme precedent
                IF (COMB(C_PICS).NE.0.AND.COMB(J).NE.0) THEN
                  IF (IMPR) THEN
                    WRITE(NTMES,*)'chacun des pics appartient deja',
     &              'a un systeme different'
                  ENDIF
!  Les deux pics prennent le numero du groupe cree en premier, cad le numero le plus faible.
!  puis une boucle sur l ensemble des pics qui avaient ete associe a un autre systeme sont recalcule.
                  IF (COMB(C_PICS).LT.COMB(J)) THEN
                    GR_A=COMB(C_PICS)
                    JFF=COMB(J)
                  ELSE
                    GR_A=COMB(J)
                    JFF=COMB(C_PICS)
                  ENDIF
! D autres pics avaient ete associes a un autre numero de systeme devenu obsolete
! renumerotation de ces pics.
                  SYSPI2(4,J)=GR_A
                  SYSPI2(4,C_PICS)=GR_A
                  DO COMPT=1,N_PICS
                    IF (COMB(COMPT).EQ.JFF) THEN
                      SYSPI2(4,COMPT)=GR_A
                      DO SP_B=1,NFREQ
                        DO SP_A=1,NBDIR 
                          IF (K3_PIC(SP_A,SP_B).EQ.JFF) THEN 
                            K3_PIC(SP_A,SP_B)=GR_A
                          ENDIF
                        ENDDO
                      ENDDO
                    ENDIF
                  ENDDO
                  GOTO 1020
                ENDIF 
!        CAS GENERAL : deux pics, dont l un au mois est initalement independant sont associes.

!            Re ecriture du syspi(3,I) 
!            """"""""""""""""""""""""""
                IF (SYSPI2(4,C_PICS).LT.SYSPI2(4,J)) THEN
                  SYSPI2(4,J)=SYSPI2(4,C_PICS)
                  GR_A=SYSPI2(4,J)
                ELSE 
                  SYSPI2(4,C_PICS)=SYSPI2(4,J)
                  GR_A=SYSPI2(4,C_PICS)
                ENDIF
                COMB(C_PICS)=GR_A
                COMB(J)=GR_A
                DO SP_B=1,NFREQ
                  DO SP_A=1,NBDIR 
                    IF ((K2_PIC(SP_A,SP_B).EQ.K2_PIC(JD_B,JF_B)).OR.
     &              (K2_PIC(SP_A,SP_B).EQ.K2_PIC(JD_A,JF_A))) THEN 
                      K3_PIC(SP_A,SP_B)=GR_A
                    ENDIF
                  ENDDO
                ENDDO

! remarque :  ici on tranforme G3
! si on initialise G3=0, alors si G3(GR_A) different de 0, ca veut dire que G3 a deja ete combine par le passe
! et merite d etre comparer aux valeurs anterieures.
! >> utilisation de M_BETA ici pour stoquer la valeur de spe3D la plus grande pour un gr_A donnee

 1020           CONTINUE
                IF (SPE3D(IP, JD_B, JF_B).GT.SPE3D(IP, JD_A, JF_A).AND.
     &          SPE3D(IP, JD_B, JF_B).GT.M_BETA(GR_A)) THEN  ! COMPARASON DES PICS A L ETAPE 2
                  G3_PIC(GR_A)=G2_PIC(J) 
                  M_BETA(GR_A)=SPE3D(IP, JD_B, JF_B)
! L indice du pic de variance local la plus forte et cette variance locale sont conserves.
                ELSEIF (SPE3D(IP, JD_A, JF_A).GT.SPE3D(IP, JD_B, JF_B)
     &          .AND.SPE3D(IP, JD_A, JF_A).GT.M_BETA(GR_A)) THEN
                  G3_PIC(GR_A)=G2_PIC(C_PICS) 
                  M_BETA(GR_A)=SPE3D(IP, JD_A, JF_A)
                ELSEIF (M_BETA(GR_A).GT.SPE3D(IP, JD_B, JF_B).AND.
     &          M_BETA(GR_A).GT.SPE3D(IP, JD_A, JF_A)) THEN
                  G3_PIC(GR_A)=G_BETA(GR_A) 
                ELSEIF (M_BETA(GR_A).GT.SPE3D(IP, JD_B, JF_B).and.
     &          M_BETA(GR_A).LT.SPE3D(IP, JD_A, JF_A)) THEN
                ELSEIF (M_BETA(GR_A).LT.SPE3D(IP, JD_B, JF_B).and.
     &          M_BETA(GR_A).GT.SPE3D(IP, JD_A, JF_A)) THEN
                ELSE
                ENDIF
                G_BETA(GR_A)=G3_PIC(GR_A) 
                IF (IMPR) THEN      
                  write(NTMES,*)'Les pics appartiennent au systeme',
     &            GR_A,'d indice',G3_PIC(GR_A)
                ENDIF
! le choix pour la nouvelle numerotation des syspic est d affilier le syspic 
! vers le numero le plus faible des deux systemes combinees
! et non pas de tenir compte de la variance du pic comme c'est le cas par la suite:
! il est possible que cette numerotation presente des sauts de valeurs.
! pour cela il faut qu'au prealable SYSPIC des 2 pics du meme systeme soit egaux.
              ELSE
                IF (IMPR) THEN  
                  WRITE(NTMES,*)'Les systemes ',C_PICS,'et',J,
     &            'ne sont pas combines'
                ENDIF
!-----------------------------------------------------------------------------------
              ENDIF !  -------- Fin de la condition de combinaison. 
!-----------------------------------------------------------------------------------
            ENDIF  
          ENDDO         
        ENDIF    
      ENDDO       
!
!      6.2. Renumerotation des pics de houle
!      """"""""""""""""""""""""""""""""""""""
      DO I_PICS=1,N_PICS
        N_COMP(I_PICS)=0        
        G4_PIC(I_PICS)=0
        M3_PIC(I_PICS)=0  
      ENDDO

      GR_A=0
      IA=1 
      DO I_PICS=1,N_PICS
        FIRST=.FALSE.
        IF (G3_PIC(I_PICS).GT.0.AND.SYSPI2(4,I_PICS).GT.0) then
          KK=G3_PIC(I_PICS)! Conservation de l'information G2 et SYSPIC des pics affectee a un systeme de houle a l'etape precedente
          IH=0   
          VAR=0.D0
          DO JF=1,NFREQ
            DO JD=1,NBDIR !K_pics=numero du pic auquel (jd,jf) est rattache
              IF (K3_PIC(JD,JF).EQ.I_PICS) THEN 
                VAR=VAR+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA 
                IH=IH+1
                K4_PIC(JD,JF)=IA         ! nouveau K4_PIC deviendra different 
                FIRST=.TRUE.
              ENDIF
            ENDDO
          ENDDO
          M3_PIC(IA)=VAR
          N_COMP(IA)=IH
          G4_PIC(IA)=KK 
!         reatribution de l indice pour les pics de houle, mais non pour les pics de mer de vent
          syspi2(4,IA)=IA
          IF (FIRST) THEN
            IA=IA+1
            FIRST=.FALSE.
            GR_A=GR_A+1
          ENDIF
        ENDIF
      ENDDO

!      6.3. Renumerotation des pics de mer de vent
!      """""""""""""""""""""""""""""""""""""""""""
      NPICSW=GR_A
      AUX1=0.D0 
      J=0
      DO I_PICS=1,N_PICS
        IF (G3_PIC(I_PICS).gt.0.and.SYSPI2(4,I_PICS).LT.0.) THEN 
          G4_PIC(NPICSW+1)=G_piws(1)
          M3_PIC(NPICSW+1)=M0_NWS(1)
          DO JF=1,NFREQ
            DO JD=1,NBDIR !K_pics=numero du pic auquel (jd,jf) est rattache
              IF (K3_PIC(JD,JF).EQ.I_PICS) THEN 
                AUX1=AUX1+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA 
                K4_PIC(JD,JF)=NPICSW+1 
                J=J+1
              ENDIF
            ENDDO
          ENDDO
          syspi2(4,NPICSW+1)=-99
          N_COMP(NPICSW+1)=J
          M3_PIC(NPICSW+1)=AUX1
        ENDIF
      ENDDO
      DO I_PICS=NPICSW+2,N_PICS
        SYSPI2(4,I_PICS)=0
      ENDDO

!-----------------------------------------------------------------------
!.....Resultats : M3_PIC (energie), K4_PIC (, SYSPI2(4,i), G4_PIC
!.....""""""""""
!-----------------------------------------------------------------------
 
!      6.4. Ecriture des resultats des systemes de vagues
!      """""""""""""""""""""""""""""""""""""""""""""""""""

 1047 FORMAT('=> pic de houle',I3,' d indice=',I5,' de variance totale'
     & ,F9.4,' m2 contient',I6,'valeurs')
 1048 FORMAT('=> pic de mer de vent',I3,' d indice=',I5,
     &' de variance totale',F9.4,' m2 contient',I6,'valeurs')

      IF (IMPR) THEN
        WRITE(NTMES,*)' Caracteristique des pics de houle'
        DO I_PICS=1,N_PICS 
          IF ((G4_PIC(I_PICS).GT.0).AND.(SYSPI2(4,I_PICS).GT.0)) THEN
            KK=G4_PIC(I_PICS)
            JF_PIC=JF_VOI(9,KK)
            JD_PIC=JD_VOI(9,KK)
            WRITE(NTMES,1047)K4_PIC(JD_PIC,JF_PIC),KK,
     &      M3_PIC(I_PICS),N_COMP(I_PICS)
          ENDIF
        ENDDO 
        IF (M0_NWS(1).GT.0) THEN
          KK=G_PIWS(1)
          JF_PIC=JF_VOI(9,KK)           
          JD_PIC=JD_VOI(9,KK) 
          WRITE(NTMES,1048) K4_PIC(JD_PIC,JF_PIC), KK,
     &    M0_NWS(1),N_COMP(NPICSW+1)
        ENDIF
      ENDIF


!     ==================================================================
!     ******************************************************************
!     7. SETP 4: SUPPRESSION OF NOISE (system of low variance)
!     ******************************************************************
!     ==================================================================

      IF (IMPR) THEN
        WRITE(6,*)  '=================================================='
        WRITE (6,*) '===========>  STEP 4  < =========================='
        WRITE(6,*)  '=================================================='
        WRITE(NTMES,*)''
        WRITE(NTMES,*)'-SPEPIX_Step4 : suppression des pics de faible
     &  variance'
        WRITE(NTMES,*)'""""""""""""""""""""""""""""""""""""""""""""""""'
      ENDIF

!     7.0.Initialisation :
!     """""""""""""""""""
      DO I_PICS=1,N_PICS
        M0_NSW(I_PICS)=0    
        M4_PIC(I_PICS)=0    
        N_COMP(I_PICS)=0
        SYSPI2(5,I_PICS)=0
        M_BID(I_PICS)=M3_PIC(I_PICS)
        G_PISW(I_PICS)=0  
      ENDDO
      DO JF=1,NFREQ
        DO JD=1,NBDIR 
          K5_PIC(JD,JF)=0
        ENDDO
      ENDDO

!    7.1. Suppression eventuelle des systemes de houle (cas de faible variance):
!    """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
      COMPT=0
      DO I_PICS=1,N_PICS
        C=0
        JFF=0
        IF (( G4_PIC(I_PICS).GT.0).AND.(SYSPI2(4,I_PICS).GT.0)) THEN
          KK=G4_PIC(I_PICS)
          JF_PIC=JF_VOI(9,KK)
          JD_PIC=JD_VOI(9,KK)
          FP=FREQ(JF_PIC)**4
          M0=M_BID(I_PICS) 
          IF (M3_PIC(I_PICS).LT.(COEF_A/(FP+COEF_B))) THEN
!           Suppression des systemes validant la condition 
            M4_PIC(I_PICS)=0
            M_BID(I_PICS)=0
            SYSPI2(5,I_PICS)=0
            DO JF=1,NFREQ
              DO JD=1,NBDIR 
                IF (K4_PIC(JD,JF).EQ.K4_PIC(JD_PIC,JF_PIC)) THEN
                  K5_PIC(JD,JF)=0      ! valeur par defaut
                  C=C+1
                ENDIF
              ENDDO
            ENDDO
            IF (IMPR) THEN
              write(NTMES,1030)I_PICS,C
            ENDIF
          ELSE
            COMPT=COMPT+1  
            SYSPI2(5,COMPT)=COMPT
            DO JF=1,NFREQ
              DO JD=1,NBDIR 
                IF (K4_PIC(JD,JF).EQ.K4_PIC(JD_PIC,JF_PIC)) THEN
                  K5_PIC(JD,JF)= COMPT
                  JFF=JFF+1
                ENDIF
              ENDDO
            ENDDO
!           Conservation des systemes le cas echeant.
            G_PISW(COMPT)=G4_PIC(I_PICS)
            M0_NSW(COMPT)=M_BID(I_PICS)  
            N_COMP(COMPT)=JFF
            IF (IMPR) THEN  
              write(NTMES,1031)I_PICS,JFF,COMPT
            ENDIF
          ENDIF
        ENDIF
      ENDDO
 1030 FORMAT(' Suppression du systeme de houle n°',I3,' il contenait'
     &         ,F8.0,'points')
 1031 FORMAT(' Conservation du systeme de houle n°',I3,
     &         'il contient',I5,'points et devient le',I3,' er/eme pic')

!   Remarque : A ce stade, la condition NPICSW = i n est pas encore ecrite, 
!   """""""""  car NPICSW relatif a l'etape 3 critere 2 est encore necessaire. 
!              Pour l'instant le nouveau NPICSW est la variable i
 
!    7.2. Suppression eventuelle du systeme de mer de vent (cas de faible variance).
!    """"""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""
      DO I_PICS=1,N_PICS
        IF (SYSPI2(4,I_PICS).EQ.-99) THEN ! mer de vent 
          JDD=0
          M0=M0_NWS(1)
          KK=G_PIWS(1)
          IF (KK.GT.0.) THEN
            JF_PIC=JF_VOI(9,KK)
            FP=FREQ(JF_PIC)**4
          ELSE
            FP=0.
          ENDIF
!         i correspond au nombre de houle sauveguarde.
!         i+1 correspond au numero du pic de mer de vent
          IF (M0.LT.(COEF_A/(FP+COEF_B))) THEN 
            M0=0  !variance nulle. .
            NPICWS=0
            M0_NWS(1)=0
            G_PIWS(1)=0
            DO JF=1,NFREQ
              DO JD=1,NBDIR
                IF (K4_PIC(JD,JF).EQ.(NPICSW+1)) THEN 
                  JDD=JDD+1
                  K5_PIC(JD,JF)=0   
                ENDIF        
              ENDDO
            ENDDO
            SYSPI2(5,COMPT+1)=0  ! valeur par defaut          
            IF (IMPR) THEN  
              WRITE(NTMES,1053)JDD
            ENDIF
          ELSE
            SYSPI2(5,COMPT+1)=-99          
            NPICWS=1
            DO JF=1,NFREQ
              DO JD=1,NBDIR
                IF (K4_PIC(JD,JF).EQ.(NPICSW+1)) THEN  !  NPICSW du step 3 CR2
                  JDD=JDD+1
                  K5_PIC(JD,JF)=COMPT+1   
                ENDIF        
              ENDDO
            ENDDO
            N_COMP(COMPT+1)=JDD
            M0_NWS(1)=M0
            IF (IMPR) THEN
              WRITE(NTMES,1054) G_PIWS(1), COMPT+1
            ENDIF
          ENDIF
        ENDIF
      ENDDO
     
      IF (IMPR) THEN  
        WRITE(NTMES,*)
      ENDIF
!     Ecriture de nombre de pic de houle et de pic significatif correspondant a la fin de l'etape 4.
      NPICSW=COMPT
      PIC_SI=NPICWS+NPICSW   

 1053 FORMAT(' Suppression du systeme de mer de vent il contenait'
     &         ,I6,'points')
 1054 FORMAT(' Conservation du systeme de mer de vent  il contient'
     &,I5,'points et devient le',I4,'eme pic')

!      resultat de variance de la mer de vent au step 3 CR2
!      """"""""""""""""""""""""""""""""""""""""""""""""""""""
      IF (IMPR) THEN
        DO I_PICS=1,N_PICS 
          IF (G_PISW(I_PICS).GT.0) THEN
            KK=G_PISW(I_PICS)
            JF_PIC=JF_VOI(9,KK)
            JD_PIC=JD_VOI(9,KK)
            WRITE(NTMES,1047)K5_PIC(JD_PIC,JF_PIC),KK,
     &      M0_NSw(I_PICS),N_COMP(I_PICS)
          ENDIF
        ENDDO 
        IF (M0_NWS(1).GT.0) THEN
          KK=G_PIWS(1)
          JF_PIC=JF_VOI(9,KK)           
          JD_PIC=JD_VOI(9,KK) 
          WRITE(NTMES,1048) K5_PIC(JD_PIC,JF_PIC), KK,
     &    M0_NWS(1),N_COMP(NPICSW+1)
        ENDIF
      ENDIF


!-----------------------------------------------------------------------------------------------
!     Resultats : >> K5 : numero du systeme ; M0_NSW : energie du systeme de houle, 
!     """"""""""  >> M0_NWS : energie du systeme de mer de vent
!-----------------------------------------------------------------------------------------------


!     ==================================================================
!     ******************************************************************
!     8. SETP 5 : COMPUTATION OF WAVE PARAMETERS PER SYSTEM
!     ******************************************************************
!     ==================================================================

!      WRITE(6,*)  '===================================================='
!      WRITE (6,*) '===========>  STEP 5  <============================='
!      WRITE(6,*)  '===================================================='
      
      IF (IMPR) THEN        
        WRITE (NTMES,*)''
        WRITE (NTMES,*) 'SPEPIX_Step 5 : Calculs des caracteristiques 
     &  des systemes'
        WRITE(NTMES,*) '"""""""""""""""""""""""""""""""""""""""""""""'
!        WRITE(NTMES,*) 'sequence n', N_SEQ
        WRITE(NTMES,*) '"""""""""""""""""'
!        WRITE(NTMES,*)'initialement, la sequence,',N_SEQ,' compte ',
!     &  N_PICS,'pics'
        WRITE(NTMES,*)'apres combinaison et reduction les',PIC_SI,' pics
     &  significatifs presentent les caracteristiques suivantes: '
      ENDIF 
     
!......Remarques : >>  ORDRE de classement des systemes de vagues 
!      """""""""""    Les houles selon l energie decroissante puis la la mer de vent
!                  >>  traitement des donnees avec K5, M0_NSW  M0_NWS  G_PISW, G_PIWS

!.....8.0.Initialisation :
!     """""""""""""""""""    
      DO JF=1,NFREQ
        DO JD=1,NBDIR
          K6_PIC(JD,JF)=K5_PIC(JD,JF)
        ENDDO
      ENDDO
      DO I_PICS=1,N_PICS
        INDICE(I_PICS)=0
        M_BID(I_PICS)=0
        M6_PIC(I_PICS)=M0_NSW(I_PICS)
        G6_PIC(I_PICS)=G_PISW(I_PICS)
        N_COMP(I_PICS)=0
      ENDDO

!.....8.1. Calcul de l'energie des systemes de vagues (Houle + Mer de vent)
!     """""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""""" 
      COMPT=0
      DO JFF=1,N_PICS
        COMPT=COMPT+1
        SP_MAX=0
        DO I_PICS=1,N_PICS
          IF (M6_PIC(I_PICS).GE.SP_MAX) THEN
            SP_MAX=M6_PIC(I_PICS)
            INDICE(COMPT)=I_PICS
          ENDIF
        ENDDO
        M_BETA(COMPT)=M6_PIC(INDICE(COMPT))
        G_BETA(COMPT)=G6_PIC(INDICE(COMPT))
        M6_PIC(INDICE(COMPT))=0.
        G6_PIC(INDICE(COMPT))=0
        IH=0
        VAR=0.D0
        IF (G_BETA(COMPT).GT.0) THEN
          KK=G_BETA(COMPT)      
          JF_PIC=JF_VOI(9,KK)     
          JD_PIC=JD_VOI(9,KK)
          DO JF=1,NFREQ
            DO JD=1,NBDIR
              IF (K6_PIC(JD,JF).EQ.K6_PIC(JD_PIC,JF_PIC)) THEN   
                K5_PIC(JD,JF)=COMPT  ! indice 1D du max du systeme
                VAR=VAR+SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA
                IH=IH+1 
              ENDIF
            ENDDO
          ENDDO
          M_BID(COMPT)=VAR
          N_COMP(COMPT)=IH
        ENDIF
      ENDDO
!
      DO I_PICS=1,N_PICS
        M0_NSW(I_PICS)=M_BETA(I_PICS)
        G_PISW(I_PICS)=G_BETA(I_PICS)
      ENDDO
!
!.....Resultats : M0_NSW : energie des systemes de houle + G_PISW : indice
!     """"""""""

!     8.2.. Calculs des parametres reduits :
!     """""""""""""""""""""""""""""""""""""" 
      DO I_PICS=1,PIC_SI
        TETA_P(I_PICS)=0
        TETA2(I_PICS)=0
      ENDDO
!
!      write(NTMES,*)'Parametres des pics de houle'
!      write(NTMES,*)'""""""""""""""""""""""""""""'
      COMPT=0
      DO I_PICS=1,min(4,N_PICS)
        IND=0
        FIRST=.TRUE.
        IF ((G_PISW(I_PICS).GT.0)) THEN 
          COMPT=COMPT+1
          KK=G_PISW(I_PICS)      
          JF_PIC=JF_VOI(9,KK)     
          JD_PIC=JD_VOI(9,KK)
          VAR=0.D0
          AUX1=0.D0
          FCO=0.D0
          FSI=0.D0
          AUX2=0.D0
!     AUX1 permet le calcul de la variance totale.
          DO JF=1,NFREQ
            DO JD=1,NBDIR
              IF (K5_PIC(JD,JF).EQ.COMPT) THEN
                IND=IND+1
                Sdfdt=SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA
                AUX1=AUX1+Sdfdt  
                VAR =VAR +Sdfdt/FREQ(JF)
                AUX2=AUX2+Sdfdt*FREQ(JF)
                FCO =FCO +Sdfdt*COS(TETA(JD))
                FSI =FSI +Sdfdt*SIN(TETA(JD))
              ENDIF
            ENDDO
          ENDDO
          IF (ABS(AUX1-M_BETA(COMPT)).GT.0.01) THEN
            WRITE(NTMES,*)'PROBLEME DE CALCUL D ENERGIE AU POINT',IP
            WRITE(NTMES,*) N_PICS,COMPT,M0_NSW(COMPT),M_BETA(COMPT),AUX1
          ENDIF
!
          A_RMS(COMPT)=1.414*SQRT(AUX1)
          HS(COMPT)=4.*SQRT(AUX1) 
          IF (HS(COMPT).LT.0.05) THEN
             A_RMS(COMPT)=0.
             HS(COMPT)=0.
             M0_NSW(COMPT)=0.
             G_PISW(COMPT)=0
             NPICSW=NPICSW-1
c$$$             write(ntmes,*)'coupure hs < 0.05m'
             COMPT=COMPT-1
             GOTO 1111
          ENDIF
          FR_MOY(COMPT)=AUX1/VAR
          FM01(COMPT)=AUX2/AUX1
          SIN_T(COMPT)=FSI/AUX1
          COS_T(COMPT)=FCO/AUX1
          TETA_P(COMPT)=atan(SIN_T(COMPT)/COS_T(COMPT))
          IF (TETA_P(COMPT).lt.0) THEN
            TETA_P(COMPT)=TETA_P(COMPT)+DEUPI
          ENDIF
!         wave age
          CP(COMPT)=GRAVIT/(DEUPI*FREQ(JF_PIC))
!         longeur d'onde  
          LAMBDA(COMPT)=GRAVIT/(DEUPI*FREQ(JF_PIC)**2)
!         Significant slope ( huang 1986)
          SLOPE(COMPT)=HS(COMPT)/LAMBDA(COMPT)
!.........Diffusion directionnelle : epselon et sigma
          EPS(COMPT)=(ABS(1-(SIN_T(COMPT)**2+COS_T(COMPT)**2)))**0.5
          SIGMA(COMPT)=(1+0.1547*EPS(COMPT)**3)*asin(EPS(COMPT))  
          N_COMP(COMPT)=IND
          HM0_SYS(COMPT,IP)=HS(COMPT)
          TP_SYS(COMPT,IP)=1./FREQ(JF_PIC)
          TMOY_SYS(COMPT,IP)=1./FR_MOY(COMPT)
          DMOY_SYS(COMPT,IP)=TETA_P(COMPT)*360./DEUPI
        ENDIF 
 1111   CONTINUE

      ENDDO

 1051 FORMAT('=> le pic',I3,1X,'Variance totale=',F9.5,1X,'HS=',F8.4,1X
     &,'Amplitude =',F8.4,1X,'Freq moy=',F8.4,1X,'Teta moy=',F8.4,1X
     &,'Eps=',F8.4,1X,'sigma = ',F8.4,1X,'contient',I6,'valeurs')

      IF (IMPR) THEN
        DO I_PICS=1,N_PICS
          IF ( M0_NSW(I_PICS).GT.0) THEN
            WRITE(NTMES,1051)I_PICS,M0_NSW(I_PICS),HS(I_PICS),
     &      A_RMS(I_PICS),FR_MOY(I_PICS),TETA_P(I_PICS),EPS(I_PICS),
     &      SIGMA(I_PICS),N_COMP(I_PICS)
          ENDIF
        ENDDO
        WRITE(NTMES,*)  '' 
      ENDIF

!      5.1. Calcul des parametres pour le systeme de mer de vent
!      """""""""""""""""""""""""""""""""""""""""""""""""""""""""""
!      write(NTMES,*)'Parametres des pics de mer de vent'
!      write(NTMES,*)'""""""""""""""""""""""""""""""""""'

!     introduction d 'une constante TETAWS(1) relatif a la mer de vent 
      IF ((NPICWS.EQ.1).AND.(G_PIWS(1).GT.0)) THEN 
        KK=G_PIWS(1)      
        JF_A=JF_VOI(9,KK)     
        JD_A=JD_VOI(9,KK)
        VAR=0.D0
        AUX1=0.D0
        FCO=0.D0
        FSI=0.D0
        K=0
        IH=NPICSW+1
        IF(IH.gt.5) goto 1112
        AUX2=0.
        DO JF=1,NFREQ
          DO JD=1,NBDIR
            IF (K5_PIC(JD,JF).EQ.K5_PIC(JD_A,JF_A)) THEN
      AUX1=AUX1+(SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA) 
      VAR=VAR+((SPE3D(IP, JD, JF)*DFREQ(JF)*DTETA)/FREQ(JF)) 
      AUX2=AUX2+(SPE3D(IP, JD, JF)*FREQ(JF)*DFREQ(JF)*DTETA) 
      FCO=FCO+(SPE3D(IP, JD, JF)*COS(TETA(JD))*DFREQ(JF)*DTETA)
      FSI=FSI+(SPE3D(IP, JD, JF)*SIN(TETA(JD))*DFREQ(JF)*DTETA)
      K=K+1
            ENDIF
          ENDDO
        ENDDO
        A_RMS(IH)=(1.414*AUX1)**0.5
        HS(IH)=4*(AUX1**0.5)
        IF (HS(IH).lt.0.05) THEN
c          WRITE(NTMES,*)'Suppression de la mer de vent si hs< 0.05m'
          G_PIWS(1)=0
          NPICWS=0
          A_RMS(IH)=0.
          HS(IH)=0.
          M0_NWS(1)=0.
          GOTO 1112
        ENDIF
        FR_MOY(IH) = AUX1/VAR
        FM01(IH) = AUX2/AUX1
        SIN_T(IH) = FSI/AUX1
        COS_T(IH) = FCO/AUX1
        TETA2(IH) = ATAN(SIN_T(IH)/COS_T(IH))
        IF (TETA2(IH).LT.0) THEN
           TETA2(IH)=TETA2(IH)+DEUPI
        ENDIF
        CP(IH)=GRAVIT/( DEUPI*FR_MOY(IH))
        LAMBDA(IH)=GRAVIT/(DEUPI*FR_MOY(IH)**2)
        SLOPE(IH)=HS(IH)/LAMBDA(IH) 
        EPS(IH)=(ABS(1-(SIN_T(IH)**2+COS_T(IH)**2)))**0.5
        SIGMA(IH)=(1+0.1547*EPS(IH)**3)*ASIN(EPS(IH))  
        N_COMP(IH)=K
        HM0_SYS(IH,IP)=HS(IH)
c$$$        IF (FREQ(JF_A).LT.1.D-10) THEN
c$$$          WRITE(*,*) 'FREQ PIC NULLE'
c$$$          STOP
c$$$        ENDIF
        TP_SYS(IH,IP)=1./FREQ(JF_A)
c$$$        IF (FR_MOY(IH).LT.1.D-10) THEN
c$$$          WRITE(*,*) 'FREQ MOY NULLE'
c$$$          STOP
c$$$        ENDIF
        TMOY_SYS(IH,IP)=1./FR_MOY(IH)
        DMOY_SYS(IH,IP)=TETA2(IH)*360./DEUPI
        IF (IMPR) THEN
          WRITE(NTMES,*)''
          WRITE(NTMES,1051) IH,M0_NWS(1),HS(IH),A_RMS(IH), FR_MOY(IH),
     &    TETA2(IH),EPS(IH),SIGMA(IH),N_COMP(IH)
          WRITE(NTMES,*)''
        ENDIF
      ENDIF 

 1112 CONTINUE

      IF (IMPR) THEN
        WRITE(NTMES,*)''
        WRITE(NTMES,*)'Verification du nombre de systemes:'
        WRITE(NTMES,*)'Total :',PIC_SI
        WRITE(NTMES,*)'Houle :',NPICSW
        WRITE(NTMES,*)'Mer de vent :',NPICWS
      ENDIF
c$$$      IF (NPICWS.EQ.1) THEN
c$$$        DO J=1,NPICSW
c$$$          IF (TETA_P(J).GT.TETA_P(NPICSW+1)) THEN
c$$$            ANGLE(J)=TETA_P(J)-TETA2(NPICSW+1)
c$$$          ELSE
c$$$            ANGLE(J)=TETA2(NPICSW+1)-TETA_P(J)
c$$$          ENDIF
c$$$          IF (IMPR) THEN
c$$$            WRITE(NTMES,*)'Angle entre le systeme de houle ',J,
c$$$     &      'et la mer de vent :',ANGLE(J)
c$$$          ENDIF
c$$$        ENDDO
c$$$      ENDIF

!     ==================================================================
!     ******************************************************************
!                    END OF THE SPECTRAL DECOMPOSITION
!     ******************************************************************
!     ==================================================================
!
      IF(N_PICS.GT.NPICSMAX) NPICSMAX=N_PICS
      DO JF=1,NFREQ
        DO JD=1,NBDIR
          JD_VOI(9,(JF-1)*NBDIR+JD)=JD
          JF_VOI(9,(JF-1)*NBDIR+JD)=JF
        ENDDO
      ENDDO
      ENDDO                     ! NPOIN
      WRITE(*,*) 'ABSENCE DE PIC SUR ',ABSENT,' POINTS DE',NPOIN
      WRITE(*,*) 'NOMBRE MAX DE PICS',NPICSMAX
      RETURN
      END SUBROUTINE 
      
      END MODULE PADINE_MOD
