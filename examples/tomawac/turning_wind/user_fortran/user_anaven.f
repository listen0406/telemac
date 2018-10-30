!                    **********************
                     SUBROUTINE USER_ANAVEN
!                    **********************
!
     &(UV,VV,X,Y,NPOIN2,AT,DDC,VX_CTE,VY_CTE)
!
!***********************************************************************
! TOMAWAC
!***********************************************************************
!
!brief    USER SPECIFIES AN ANALYTICAL WIND
!+               (CAN BE VARIABLE IN TIME).
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| COMPUTATION TIME
!| DDC            |-->| DATE OF COMPUTATION BEGINNING
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D
!| UV             |<--| WIND VELOCITY ALONG X AT THE MESH POINTS
!| VV             |<--| WIND VELOCITY ALONG Y AT THE MESH POINTS
!| VX_CTE         |-->| WIND ALONG X (CONSTANT VALUE IN STEERING FILE)
!| VY_CTE         |-->| WIND ALONG Y (CONSTANT VALUE IN STEERING FILE)
!| X              |-->| ABSCISSAE OF POINTS IN THE MESH
!| Y              |-->| ORDINATES OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_USER_ANAVEN => USER_ANAVEN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             ::  NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: AT    , DDC   , VX_CTE, VY_CTE
      DOUBLE PRECISION, INTENT(IN)    :: X (NPOIN2)    , Y (NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT)    :: UV(NPOIN2)    , VV(NPOIN2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IP
      DOUBLE PRECISION UCONST, VCONST, VITES , DIR_1 , DIR_2 , CNVR
!
!-----------------------------------------------------------------------
!
!
!.....VITES  : vitesse du vent en m/s (constante ici)
!.....DIRR_1 : direction initiale du vent (en degres, par rapport au Nord)
!.....DIRR_2 : direction finale   du vent (en degres, par rapport au Nord)
!              NB : il s'agit de directions vers ou souffle le vent.
      VITES=20.D0
      DIR_1=90.D0
      DIR_2=30.D0
!
      CNVR=3.141592654D0/180.D0
!
      IF (AT.LT.28790.D0) THEN
        UCONST=VITES*SIN(DIR_1*CNVR)
        VCONST=VITES*COS(DIR_1*CNVR)
      ELSE
        UCONST=VITES*SIN(DIR_2*CNVR)
        VCONST=VITES*COS(DIR_2*CNVR)
      ENDIF
!
      DO IP=1,NPOIN2
        UV(IP)=UCONST
        VV(IP)=VCONST
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
