!                    ************************
                     PROGRAM HOMERE_TELEMAC2D
!                    ************************
!
!
!***********************************************************************
! TELEMAC2D   V6P3                                   21/08/2010
!***********************************************************************
!
!brief    1) READS ALL NECESSARY DATA.
!+
!+            2) CALLS TELEMAC2D AND SISYPHE IN CASE OF COUPLING.
!
!note     IN CASE OF PARAMETER ESTIMATION, HOMERE_ADJ_T2D IS
!+            CALLED INSTEAD OF HOMERE_TELEMAC2D.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC, ONLY : COUPLING
      USE DECLARATIONS_TELEMAC2D
      USE DECLARATIONS_SISYPHE, ONLY : SIS_FILES,MAXLU_SIS
      USE DECLARATIONS_TOMAWAC, ONLY : WAC_FILES,MAXLU_WAC
      USE INTERFACE_TELEMAC2D
!
      IMPLICIT NONE
      INTEGER     LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER TDEB(8),TFIN(8),NCAR,IFLOT
!
      CHARACTER(LEN=24), PARAMETER :: CODE1='TELEMAC2D               '
      CHARACTER(LEN=24), PARAMETER :: CODE2='SISYPHE                 '
      CHARACTER(LEN=24), PARAMETER :: CODE3='TOMAWAC                 '
!
      CHARACTER(LEN=250) PATH
      CHARACTER(LEN=144) MOTCAR(MAXKEY),FILE_DESC(4,MAXKEY)
      CHARACTER(LEN=144) DUMMY
!
!======================================================================
!
!     INITIALISES FILES (NAMES OF FILES=' ' AND LOGICAL UNITS =0)
!     GETTING NCSIZE BY CALLING P_INIT
!
      CALL BIEF_INIT(CODE1,PATH,NCAR,.TRUE.)
!
!     INITIAL TIME FOR COMPUTATION DURATION
!
      CALL DATE_AND_TIME(VALUES=TDEB)
!
!     PRINTS BANNER TO LISTING
!
      IF(LNG.EQ.1) WRITE(LU,100)
      IF(LNG.EQ.2) WRITE(LU,101)
      WRITE(LU,102)
100   FORMAT(/////,1X,'LISTING DE TELEMAC-2D ',78('-'))
101   FORMAT(/////,1X,'LISTING OF TELEMAC-2D ',78('-'))
102   FORMAT(/////,
     &14X,'   TTTTT  EEEEE  L      EEEEE  M   M  AAAAA  CCCCC',/,
     &14X,'     T    E      L      E      MM MM  A   A  C    ',/,
     &14X,'     T    EEE    L      EEE    M M M  AAAAA  C    ',/,
     &14X,'     T    E      L      E      M   M  A   A  C    ',/,
     &14X,'     T    EEEEE  LLLLL  EEEEE  M   M  A   A  CCCCC',/,
     &14X,'                                                  ',/,
     &14X,'           2D    VERSION 6.3    FORTRAN 90        ',/,
     &14X,'                 WITH SEVERAL TRACERS             ',/,
     &14X,'           COUPLED WITH SISYPHE AND TOMAWAC       ',/,
     &14X,/////)
!
!-----------------------------------------------------------------------
!
!     READS THE STEERING FILE
!
!
      DUMMY = ' '
      CALL LECDON_TELEMAC2D(MOTCAR,FILE_DESC,PATH,NCAR,DUMMY,DUMMY)
!
!-----------------------------------------------------------------------
!
!     OPENS THE FILES FOR TELEMAC2D
!
      IFLOT = 0
      CALL BIEF_OPEN_FILES(CODE1,T2D_FILES,MAXLU_T2D,PATH,NCAR,
     &                     INCLUS(COUPLING,'SISYPHE').OR.
     &                     INCLUS(COUPLING,'TOMAWAC'),
     &                     IFLOT,1,.FALSE.)
!
!-----------------------------------------------------------------------
!
!     ALLOCATES MEMORY
!
      CALL POINT_TELEMAC2D
!
!-----------------------------------------------------------------------
!
!     INITIALISES SISYPHE
!
      IF(INCLUS(COUPLING,'SISYPHE')) THEN
!
        IF(LNG.EQ.1) WRITE(LU,103)
        IF(LNG.EQ.2) WRITE(LU,104)
        WRITE(LU,105)
103     FORMAT(/////,1X,'LISTING DE SISYPHE AVEC COUPLAGE',78('-'))
104     FORMAT(/////,1X,'LISTING OF SISYPHE WITH COUPLING',78('-'))
105     FORMAT(/////,
     &  14X,'    SSSS I   SSSS Y   Y PPPP  H   H EEEEE' ,/,
     &  14X,'   S     I  S      Y Y  P   P H   H E    ' ,/,
     &  14X,'    SSS  I   SSS    Y   PPPP  HHHHH EEEE  ',/,
     &  14X,'       S I      S   Y   P     H   H E     ',/,
     &  14X,'   SSSS  I  SSSS    Y   P     H   H EEEEE' ,/,
     &  14X,'                                          ',/,
     &  14X,'                VERSION 6.3               ',/,
     &  14X,'      COUPLED WITH TELEMAC-2D INTERNALLY  ',/,
     &  14X,/////)
!
      CALL LECDON_SISYPHE(MOTCAR,FILE_DESC,PATH,NCAR,CODE1)
!
      CALL BIEF_OPEN_FILES(CODE2,SIS_FILES,MAXLU_SIS,PATH,NCAR,
     &                     .TRUE.,IFLOT,2,.FALSE.)
!
!     RESETS TELEMAC2D CONFIGURATION
!
      CALL CONFIG_CODE(1)
!
!     MEMORY ORGANISATION
!
      CALL POINT_SISYPHE
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!     INITIALISES TOMAWAC
!
      IF(INCLUS(COUPLING,'TOMAWAC')) THEN
!
        WRITE(LU,106)
        WRITE(LU,107)
106     FORMAT(100('-'),////////,
     &  16X,
     &  'TTTTT  OOOOO  M   M  AAAAA  W   W  AAAAA  CCCCC '
     &  ,/,16X,
     &  '  T    O   O  MM MM  A   A  W   W  A   A  C     '
     &  ,/,16X,
     &  '  T    O   O  M W M  AAAAA  W W W  AAAAA  C     '
     &  ,/,16X,
     &  '  T    O   O  M   M  A   A  WW WW  A   A  C     '
     &  ,/,16X,
     &  '  T    OOOOO  M   M  A   A  W   W  A   A  CCCCC '
     &  ,//)
107     FORMAT(15X,
     &  '               |    |    |                 '
     &  ,/,15X,
     &  '              )_)  )_)  )_) _              '
     &  ,/,15X,
     &  '             )___))___))___)\              '
     &  ,/,15X,
     &  '             )____)____)_____)\\           '
     &  ,/,15X,
     &  '           _____|____|____|____\\\__       '
     &  ,/,15X,
     &  '  ---------\               6.3  /---------  '
     &  ,/,15X,
     & '    ^^^^^^^^^^^^^^^^^^^^^^^^^^^             '
     &  ,/,15X,
     &  '         ^^^^      ^^^^     ^^^    ^^      '
     &  ,/,15X,
     &  '             ^^^^      ^^^                 '
     &,///)
!
      CALL LECDON_TOMAWAC(FILE_DESC,PATH,NCAR,CODE3)
      CALL BIEF_OPEN_FILES(CODE3,WAC_FILES,MAXLU_WAC,PATH,NCAR,
     &                     .TRUE.,IFLOT,3,.FALSE.)
!
!     RESETS TELEMAC2D CONFIGURATION
!
      CALL CONFIG_CODE(1)
!
!     MEMORY ORGANISATION
!
      CALL POINT_TOMAWAC
!
      ENDIF
!
!=======================================================================
!
      IF(ESTIME.EQ.' ') THEN
!
!-----------------------------------------------------------------------
!
!     STANDARD MODE: ONE TELEMAC2D CALL
!
      CALL TELEMAC2D(PASS=-1,ATDEP=0.D0,NITER=0,CODE='       ')
!
!-----------------------------------------------------------------------
!
      ELSE
!
!-----------------------------------------------------------------------
!
!       PARAMETER ESTIMATION MODE : CALLS HOMERE_ADJ_T2D
!
        CALL HOMERE_ADJ_T2D
!
      ENDIF
!
!=======================================================================
!
!     CLOSES FILES
!
      CALL BIEF_CLOSE_FILES(CODE1,T2D_FILES,MAXLU_T2D,.TRUE.)
!
      IF(INCLUS(COUPLING,'SISYPHE')) THEN
        CALL CONFIG_CODE(2)
        CALL BIEF_CLOSE_FILES(CODE2,SIS_FILES,MAXLU_SIS,.FALSE.)
      ENDIF
!
      IF(INCLUS(COUPLING,'TOMAWAC')) THEN
        CALL CONFIG_CODE(3)
        CALL BIEF_CLOSE_FILES(CODE3,WAC_FILES,MAXLU_WAC,.FALSE.)
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(LNG.EQ.1) WRITE(LU,10)
      IF(LNG.EQ.2) WRITE(LU,11)
10    FORMAT(1X,///,1X,'FIN NORMALE DU PROGRAMME',///)
11    FORMAT(1X,///,1X,'CORRECT END OF RUN',///)
!
!-----------------------------------------------------------------------
!
!     TIME OF END OF COMPUTATION
!
      CALL DATE_AND_TIME(VALUES=TFIN)
      CALL ELAPSE(TDEB,TFIN)
!
!-----------------------------------------------------------------------
!
      STOP
      END
C                       *****************
                        SUBROUTINE CONDIN
C                       *****************
C
C***********************************************************************
C TELEMAC-2D VERSION 5.0         19/08/98  J-M HERVOUET TEL: 30 87 80 18
C
C***********************************************************************
C
C     FONCTION  : INITIALISATION DES GRANDEURS PHYSIQUES H, U, V ETC
C
C-----------------------------------------------------------------------
C                             ARGUMENTS
C .________________.____.______________________________________________
C |      NOM       |MODE|                   ROLE
C |________________|____|______________________________________________
C |                | -- |  
C |________________|____|______________________________________________
C MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)
C***********************************************************************
C
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
C
      IMPLICIT NONE
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
C
C+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
C
C
C+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
C  
      INTEGER ITRAC
C
C-----------------------------------------------------------------------
C
C   INITIALISATION DU TEMPS
C
      AT = 0.D0
C
C-----------------------------------------------------------------------
C
C   INITIALISATION DES VITESSES : VITESSES NULLES
C
      CALL OS( 'X=0     ' , X=U )
      CALL OS( 'X=0     ' , X=V )
C
C-----------------------------------------------------------------------
C
C   INITIALISATION DE H , LA HAUTEUR D'EAU
C
      IF(CDTINI(1:10).EQ.'COTE NULLE') THEN
        CALL OS( 'X=C     ' , H , H  , H , 0.D0 )
        CALL OS( 'X=X-Y   ' , H , ZF , H , 0.D0 )
      ELSEIF(CDTINI(1:14).EQ.'COTE CONSTANTE') THEN
        CALL OS( 'X=C     ' , H , H  , H , COTINI )
        CALL OS( 'X=X-Y   ' , H , ZF , H , 0.D0   )
      ELSEIF(CDTINI(1:13).EQ.'HAUTEUR NULLE') THEN
        CALL OS( 'X=C     ' , H , H  , H , 0.D0  )
      ELSEIF(CDTINI(1:13).EQ.'PARTICULIERES') THEN
C  ZONE A MODIFIER                                                      
       STOP 'CONDITIONS PARTICULIERES A PROGRAMMER'                 
C  FIN DE LA ZONE A MODIFIER      
      ELSE
        WRITE(LU,*) 'CONDIN : CONDITION INITIALE NON PREVUE : ',CDTINI
        STOP
      ENDIF
C
      CALL CORSUI(H%R,U%R,V%R,ZF%R,X,Y,NPOIN)   
C
C-----------------------------------------------------------------------
C
C   INITIALISATION DU TRACEUR
C
      IF(NTRAC.GT.0) THEN
        DO ITRAC=1,NTRAC
          CALL OS( 'X=C     ' , X=T%ADR(ITRAC)%P , C=TRAC0(ITRAC) )
        ENDDO
      ENDIF
C
C-----------------------------------------------------------------------
C
C INITIALISATION DE LA VISCOSITE
C
      CALL OS( 'X=C     ' , VISC , VISC , VISC , PROPNU )
C
C-----------------------------------------------------------------------
C
      RETURN
      END
C               ***************************************************    
                DOUBLE PRECISION FUNCTION DISTAN(X1,Y1,X2,Y2,X3,Y3)      
C               ***************************************************      
C                                                                        
C*********************************************************************** 
C PROGICIEL : TELEMAC           23/07/91                                 
C                                                                       
C*********************************************************************** 
C                                                                       
C   FONCTION : CETE FONCTION CALCULE LA DISTANCE ENTRE UNE DROITE        
C ET UN POINT SUR LE MAILLAGE                                           
C----------------------------------------------------------------------- 
C                             ARGUMENTS                                  
C .________________.____.______________________________________________. 
C |      NOM       |MODE|                   ROLE                       | 
C |________________|____|______________________________________________|
C |    X1          | -->  ABSCISSE DU PREMIER POINT SUR LA DROITE       
C |    Y1          | -->| COORDONNEE DU PREMIER POINT SUR LA DROITE    
C |    X2          | -->  ABSCISSE DU DEUXIEME POINT SUR LA DROITE     
C |    Y2          | -->| COORDONNEE DU DEUXIEME POINT SUR LA DROITE    
C |    X           | -->| ABSCISSE DU POINT POUR LEQUEL ON CHERCHE DIST1 
C |    Y           | -->| COORDONNEE DU POINT POUR LEQUEL ON CHERCHE DIS 
C |    DISTAN      |<-- |  DISTANCE ENTRE LA DROITE ET LE POINT         
C |________________|____|_______________________________________________ 
C MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)  
C*********************************************************************** 
C                                                                        
C                                                                        
      IMPLICIT NONE                                                      
      DOUBLE PRECISION X1,X2,X3,Y1,Y2,Y3                                 
      DOUBLE PRECISION A1,B1,C1,DET                                      
      INTRINSIC SQRT                                                     
      A1=Y1-Y2                                                           
      B1=-X1+X2                                                          
      C1=X1*Y2-X2*Y1                                                     
      DET=SQRT((A1**2)+(B1**2))                                          
      DISTAN=((A1*X3)+(B1*Y3)+C1)/DET                                    
      RETURN                                                             
      END                                                               
C                       *****************                                
                        SUBROUTINE CORSUI                                 
C                       *****************                                
C                                                                         
C                                                                        
     *(H,U,V,ZF,X,Y,NPOIN)                                              
C                                                                        
C***********************************************************************  
C PROGICIEL : TELEMAC           01/03/90    J-M HERVOUET                  
C*********************************************************************** 
C                                                                      
C  FONCTION  : FONCTION DE CORRECTION DES FONDS RELEVES                
C                                                                      
C              CE SOUS-PROGRAMME UTILITAIRE NE FAIT RIEN DANS LA       
C              VERSION STANDARD. IL EST A LA DISPOSITION DES              
C              UTILISATEURS, POUR LISSER OU CORRIGER DES FONDS SAISIS    
C              PAR EXEMPLE.                                               
C                                                                        
C-----------------------------------------------------------------------  
C                             ARGUMENTS                                   
C .________________.____.______________________________________________   
C |      NOM       |MODE|                   ROLE                          
C |________________|____|_______________________________________________  
C |      ZF        |<-->| FOND A MODIFIER.                                
C |      X,Y,(Z)   | -->| COORDONNEES DU MAILLAGE (Z N'EST PAS EMPLOYE).  
C |      NPOIN     | -->| NOMBRE DE POINTS DU MAILLAGE.                   
C |________________|____|______________________________________________   
C MODE : -->(DONNEE NON MODIFIEE), <--(RESULTAT), <-->(DONNEE MODIFIEE)   
C-----------------------------------------------------------------------  
C                                                                         
C PROGRAMME APPELANT : TELMAC                                             
C PROGRAMMES APPELES : RIEN EN STANDARD                                   
C                                                                         
C***********************************************************************  
C                                                                         
      IMPLICIT NONE                                                       
C                                                                         
      INTEGER NPOIN,I                                                
C                                                                         
      DOUBLE PRECISION H(*),X(*),Y(*),ZF(*),U(*),V(*)                     
C                                                                         
      DOUBLE PRECISION DISTAN,X1,X2,Y1,Y2,HD                              
      EXTERNAL DISTAN                                                     
C                                                                         
C-----------------------------------------------------------------------  
C                                                                         
C   INITIALISATION DES VARIABLES POUR LE CALCUL DE LA SITUATION DU POINT 
C   X1,Y1,X2,Y2 POINT DEFINISANT LA DROITE DE LIMITE DE BARRAGE          
C   X3,Y3 POINT DEFINISANT LES COORDONNEES D POINT A DROITE DE LIMITE DE 
C                                                                        
       X1= 4701.183D0                                                     
       Y1= 4143.407D0                                                    
       X2= 4655.553D0                                               
       Y2= 4392.104D0                                                    
C                                                                       
       DO 99 I=1,NPOIN                                                  
         HD=DISTAN(X1,Y1,X2,Y2,X(I),Y(I))                              
         IF(HD.GT.0.001D0) THEN                                                                                                                                                      
           H(I) = 100.D0 - ZF(I)                                        
           U(I) = 0.D0                                                   
           V(I) = 0.D0                                                  
         ENDIF                                                           
C                                                                         
C  ZONE DERRIERE LE BARRAGE MAIS QUI N'EST PAS DANS                      
C  LA RETENUE.                                                            
C                                                                        
         IF((X(I)-4500.D0)**2+(Y(I)-5350.D0)**2.LT.200.D0**2) THEN       
           H(I)=0.D0                                                      
         ENDIF                                                            
C                                                                         
99     CONTINUE
C                                                                         
C-----------------------------------------------------------------------  
C                                                                         
      RETURN                                                              
      END
