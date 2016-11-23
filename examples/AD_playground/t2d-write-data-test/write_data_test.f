         SUBROUTINE AD_TELEMAC2D_END()
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
c$$$      USE INTERFACE_TELEMAC2D, EX_TELEMAC2D => TELEMAC2D
c$$$      USE INTERFACE_SISYPHE, ONLY: SISYPHE
c$$$      USE INTERFACE_TOMAWAC, ONLY: WAC
c$$$      USE GRACESTOP
c$$$      USE FRICTION_DEF
c$$$!     MODULE SPECIFIC TO COUPLING WITH ESTEL-3D
c$$$      USE M_COUPLING_ESTEL3D
c$$$!     OIL SPILL MODEL
c$$$      USE OILSPILL
c$$$!     ALGAE MODEL
c$$$      USE ALGAE_TRANSP
c$$$!      USE TEL4DEL, ONLY: TEL4DELWAQ
c$$$!
      IMPLICIT NONE

!         SUBROUTINE AD_TELEMAC2D_END()
!UHM ----------------------------------------------------
!UHM ----------------------------------------------------
      
         PRIVE%ADR(1)%P%R = -9999


	  !| LEOPRD         |-->| GRAPHIC PRINTOUT PERIOD
	  !| LISPRD         |-->| LISTING PRINTOUT PERIOD
	  
c$$$!                    **********************
c$$$                     SUBROUTINE BIEF_DESIMP
c$$$!                    **********************
c$$$!a
c$$$     &(FORMAT_RES,VARSOR,N,NRES,STD,AT,LT,LISPRD,LEOPRD,
c$$$     & SORLEO,SORIMP,MAXVAR,TEXTE,PTINIG,PTINIL,MESH,
c$$$     & IIMP,ILEO,COMPGRAPH)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FORMAT_RES     |-->| FORMAT OF RESULT FILE
!| LEOPRD         |-->| GRAPHIC PRINTOUT PERIOD
!| LISPRD         |-->| LISTING PRINTOUT PERIOD
!| MAXVAR         |-->| MAXIMUM OF VARIABLES IN THE FILE
!| N              |-->| NUMBER OF POINTS IN THE MESH
!| NRES           |-->| LOGICAL UNIT OF THE RESULTS FILE
!| PTINIG         |-->| NUMBER OF FIRST TIME STEP FOR GRAPHIC PRINTOUTS
!| PTINIL         |-->| NUMBER OF FIRST TIME STEP FOR LISTING PRINTOUTS
!| SORIMP         |-->| ARRAY OF LOGICAL SAYING IF VARIABLES MUST BE PUT
!|                |   | IN THE LISTING
!| SORLEO         |-->| ARRAY OF LOGICAL SAYING IF VARIABLES MUST BE PUT
!|                |   | IN THE RESULTS FILE
!| STD            |-->| BINARY OF RESULTS FILE (IBM,I3E,STD)
!| TEXTE          |-->| NAMES AND UNITS OF VARIABLES
!| VARSOR         |-->| BLOCK WITH VARIABLES TO BE PRINTED OR COPIED
!| MESH (OPTIONAL)|-->| MESH STRUCTURE
!| ILEO & IIMP)   |-->| LOGICAL FOR LISTING AND GRAPHICAL OUTPUTS
!| COMPGRAPH      |-->| COUNTER FOR FV GRAPHICAL OUTPUTS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

          CALL BIEF_DESIMP(T2D_FILES(T2DRES)%FMT,PRIVE%ADR(1)%p,  !VARSOR,
     &            NPOIN,T2D_FILES(T2DRES)%LU,'STD',2*DT,2, ! 2*DT = 2*Zeitschritt[s] , 2 = Integer des 2.Zeitschritts
     &            LISPRD,LEOPRD,
     &            SORLEO,SORIMP,MAXVAR,TEXTE,PTINIG,PTINIL) ! ,True,True = Jeder Zeitschritt ausgeben

c$$$          CALL BIEF_DESIMP(T2D_FILES(T2DRES)%FMT,VARSOR, !PRIVE%ADR(1)%p,
c$$$     &            NPOIN,T2D_FILES(T2DRES)%LU,'STD',
c$$$     &       2*DT,2, ! 2*DT = 2*Zeitschritt[s] , 2 = Integer des 2.Zeitschritts
c$$$!     &        1,1, 
c$$$     &            LISPRD,LEOPRD,
c$$$     &            SORLEO,SORIMP,MAXVAR,'Variable23',1,1) ! ,True,True = Jeder Zeitschritt ausgeben

!UHM ----------------------------------------------------
!UHM -


      RETURN
      END

