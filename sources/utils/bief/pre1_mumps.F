!                   *********************
                    SUBROUTINE PRE1_MUMPS
!                   *********************
!
     &(NPOIN,NSEGB,GLOSEGB,DAB1,XAB1,
     & XX1,CVB1,TYPEXT1,KNOLG,NPOIN_TOT)
!
!***********************************************************************
! MUMPSVOID   V7P1
!***********************************************************************
!
!brief    CALLS THE DIRECT SOLVER MUMPS.
!+        IF MUMPS IS NOT INSTALLED : EMPTY SUBROUTINES ARE USED INSTEAD.
!
!history  WA BREUGEM. (IMDC)
!+        28/03/2024
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CVB1      |-->| SECONDS MEMBRES
!| DAB1           |---|
!| GLOSEGB        |---|
!| NPOIN          |-->| NOMBRE D'INCONNUES
!| NSEGB          |-->| NOMBRE DE SEGMENTS
!| TYPEXT         |-->| TYPE OF EXTRA-DIAGONAL TERMS OF MATRICES
!| XAB1           |---|
!| XX1       |<--| SOLUTIONS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE SOLVE_MUMPS_PAR
!

      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,NSEGB,NPOIN_TOT
      INTEGER, INTENT(IN) :: GLOSEGB(NSEGB*2),KNOLG(*)
      DOUBLE PRECISION, INTENT(IN)    :: DAB1(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: XAB1(NSEGB)
      DOUBLE PRECISION, INTENT(INOUT) :: XX1(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: CVB1(NPOIN)
      CHARACTER(LEN=1), INTENT(IN)    :: TYPEXT1
      
      DOUBLE PRECISION, ALLOCATABLE, SAVE :: XABTMP(:)
      INTEGER :: IERR,ISEG

      LOGICAL, SAVE :: DEJA = .FALSE.
!
#if defined HAVE_MUMPS
!

!
!     1. RESOLUTION : APPEL A MUMPS
!     =============================
!
      !TODO; find other solution for DEJA statement
      IF (.NOT.DEJA) THEN
         DEJA = .TRUE.
         CALL SOLVE_MUMPS_INIT(1,NPOIN,NPOIN_TOT,NSEGB,'Q',KNOLG)
      ENDIF

      IF (TYPEXT1.EQ.'S') THEN
        IF (.NOT.ALLOCATED(XABTMP)) THEN
           ALLOCATE(XABTMP(2*NSEGB),STAT=IERR)
           CALL CHECK_ALLOCATE(IERR,'PRE1_MUMPS::XABTMP')
        ELSEIF (SIZE(XABTMP).NE.2*NSEGB) THEN
           DEALLOCATE(XABTMP)
           ALLOCATE(XABTMP(2*NSEGB),STAT=IERR)
           CALL CHECK_ALLOCATE(IERR,'PRE1_MUMPS::XABTMP')
        ENDIF
        DO ISEG=1,NSEGB
           XABTMP(ISEG) = XAB1(ISEG)
           XABTMP(ISEG+NSEGB) = XAB1(ISEG)
        ENDDO
      ELSE
        WRITE (LU,*) 'IMPLEMENT YOURSELF'
        CALL PLANTE (1)
      ENDIF


      !TODO: CHECK WHY SYMMETRIC MATRIX ALSO NEED TO BE DONE WITH 'Q' IN MUMPS (MAYBE BECAUSE THEY NEED TO BE POSITIVE DEFINITE?)
      CALL SOLVE_MUMPS_1(NPOIN,NSEGB,GLOSEGB,NSEGB,DAB1,
     &                     XABTMP,XX1,CVB1,'Q',KNOLG,
     &                     NPOIN_TOT)

!
#else
      WRITE(LU,2019)
2019  FORMAT(1X,'MUMPS NOT INSTALLED IN THIS SYSTEM',/,1X,
     &     'CHOOSE OTHER METHOD ',///)
      CALL PLANTE(1)
      STOP
#endif
!
!-----------------------------------------------------------------------
!
      RETURN
      END
