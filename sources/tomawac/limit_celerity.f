!                    *************************
                     SUBROUTINE LIMIT_CELERITY
!                    *************************
!
     &               (NPOIN2,NPLAN,CX,CY,CT,CF,IFF)
!
!***********************************************************************
! TOMAWAC   V8P1                                   08/05/2020
!***********************************************************************
!
!brief   COMPUTES THE PROAGATION IN SPECTRAL SPACE ()
!
!note
!
!reference
!
!+
!
!
!history  A BREUGEM (IMDC)
!+        07/05/2020
!+        V8P1
!+   Calcul
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DT              |-->| TIME STEP



!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_PARALLEL, ONLY: P_ISUM
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TOMAWAC, ONLY : SURDET,
     &   NF, PI,F1,RAISF,LIMIT_REF_VEL
!      USE INTERFACE_TOMAWAC, EX_PROPA_SPEC => PROPA_SPEC
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)   ::NPOIN2,NPLAN
      DOUBLE PRECISION, DIMENSION(NPOIN2,NPLAN), INTENT(IN)    :: CX,CY
      DOUBLE PRECISION, DIMENSION(NPOIN2,NPLAN), INTENT(INOUT) :: CT
      DOUBLE PRECISION, DIMENSION(NPOIN2,NPLAN), INTENT(INOUT),
     & OPTIONAL   :: CF

!TODO: Make interface for optional variables

      INTEGER, INTENT(IN)   :: IFF
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER :: IP, ITHETA, IPLAN
      DOUBLE PRECISION ::  DTHETA, DF, CMAX

      !TODO DETERMINE OPTIMAL VALUE ADD TO .CAS FILE
      ! LIMIT MAXIMUM CELERITY DUE TO DEPTH INDUCED REFRACTION
      LOGICAL :: LIMIT_CT
      ! LIMIT MAXIMUM CELERITY DUE TO CURRENT INDUCED REFRACTION
      LOGICAL :: LIMIT_CF
      ! FACTOR FOR MAXIMUM CELERITY DUE TO DEPTH INDUCED REFRACTION
      DOUBLE PRECISION, PARAMETER :: ALFA_THETA = 0.9
      ! FACTOR FOR MAXIMUM CELERITY DUE TO CURRENT INDUCED REFRACTION
      DOUBLE PRECISION, PARAMETER :: ALFA_F = 0.9
      !TODO: add alfa to .cas file

      LOGICAL, SAVE ::DEJA = .FALSE.
      INTEGER :: IERR
      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:), SAVE :: CTMP

!-----------------------------------------------------------------------
!     INITIALISATION
!-----------------------------------------------------------------------

      LIMIT_CT = .FALSE.
      LIMIT_CF = .FALSE.

      !TODO: MOVE TEMPORARY ARRAY, SAVE FORBIDDEN. :-(
      IF (.NOT. DEJA) THEN
         DEJA = .TRUE.
         ALLOCATE(CTMP(NPOIN2),STAT=IERR)
         CALL CHECK_ALLOCATE(IERR,'LIMIT_CELERITY:CTMP')
      ENDIF

      IF (LIMIT_REF_VEL.EQ.3 .OR. LIMIT_REF_VEL.EQ.1) THEN
        LIMIT_CT = .TRUE.
      ENDIF

      IF (LIMIT_REF_VEL.EQ.3 .OR. LIMIT_REF_VEL.EQ.2) THEN
        LIMIT_CF = .TRUE.
      ENDIF

      IF (.NOT.PRESENT(CF)) THEN
         LIMIT_CF = .FALSE.
      ENDIF


!-----------------------------------------------------------------------
!     LIMTER FOR DEPTH INDUCED REFRACTION
!-----------------------------------------------------------------------

      IF (LIMIT_CT) THEN

         !DETERMINE MAXIMUM CELERITY
         DTHETA = 2.0D0*PI/DBLE(NPLAN)
         DO IP=1,NPOIN2
            CTMP(IP) = ALFA_THETA*DTHETA*SQRT(SURDET(IP))
         ENDDO

         DO ITHETA=1,NPLAN
           DO IP=1,NPOIN2
              CMAX = CTMP(IP)*SQRT(CX(IP,ITHETA)**2 +
     &                             CY(IP,ITHETA)**2)
               CT(IP,ITHETA) =
     &           SIGN(MIN(CMAX,ABS(CT(IP,ITHETA))),CT(IP,ITHETA))
           ENDDO
         ENDDO
      ENDIF

!-----------------------------------------------------------------------
!     LIMTER FOR CURRENT INDUCED REFRACTION
!-----------------------------------------------------------------------


      IF (LIMIT_CF) THEN
         DO IP=1,NPOIN2
            CTMP(IP) = ALFA_F*SQRT(SURDET(IP))
         ENDDO
         DF = F1*(RAISF**(IFF+1)-RAISF**(IFF))
         DO ITHETA=1,NPLAN
            DO IP=1,NPOIN2
               CMAX  = CTMP(IP)*DF *SQRT(CX(IP,ITHETA)**2 +
     &                                   CY(IP,ITHETA)**2)
               CF(IP,ITHETA) =
     &            SIGN(MIN(CMAX,ABS(CF(IP,ITHETA))),CF(IP,ITHETA))
             ENDDO
         ENDDO
      ENDIF

!
!
      RETURN
      END

