!                   ************************
                    PROGRAM HOMERE_TELEMAC2D
!                   ************************
!
!
!***********************************************************************
! TELEMAC2D   V7P3
!***********************************************************************
!
!brief    1) READS ALL NECESSARY DATA.
!+
!+            2) CALLS TELEMAC2D AND SISYPHE IN CASE OF COUPLING.
!
!note     IN CASE OF PARAMETER ESTIMATION, HOMERE_ADJ_T2D IS
!+            CALLED INSTEAD OF HOMERE_TELEMAC2D.
!
!history  R. ATA
!+        10/11/2014
!+        V7P0
!+        add waq variables for lecdon_telemac2d
!
!history  F. HUANG (CLARKSON U.) AND S.E. BOURBAN (HRW)
!+        19/11/2016
!+        V7P3
!+        Coupling TELEMAC-2D with KHIONE (ice modelling component)
!
!history  A. LEROY (LNHE) & J-M HERVOUET (jubilado)
!+        26/09/2017
!+        V7P3
!+        Convergence procedure updated.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
      CHARACTER(LEN=PATH_LEN) DUMMY

      INTEGER :: IERR = -1
!
!-----------------------------------------------------------------------
!
      DUMMY = ' '
      CALL T2D_READ_CASE(
     &        DUMMY,DUMMY,
     &        DUMMY,DUMMY,
     &        DUMMY,DUMMY,
     &        DUMMY,DUMMY,
     &        DUMMY,DUMMY,
     &        DUMMY,DUMMY,
     &        .TRUE.,IERR)
      CALL CHECK_CALL(IERR, 'T2D_READ_CASE')
!
!-----------------------------------------------------------------------
!
      CALL T2D_ALLOCATION(.FALSE.,IERR)
      CALL CHECK_CALL(IERR, 'T2D_ALLOCATION')
!
!-----------------------------------------------------------------------
!
      CALL T2D_INIT(IERR)
      CALL CHECK_CALL(IERR, 'T2D_INIT')
!
!-----------------------------------------------------------------------
!
      DO WHILE(.NOT.T2D_COMPUTATION_ENDED())

        CALL T2D_STEP(IERR)
        CALL CHECK_CALL(IERR, 'T2D_STEP')

        CALL T2D_WRITE_RES(ierr)
        CALL CHECK_CALL(IERR, 'T2D_WRITE_RES')

      ENDDO
!
!-----------------------------------------------------------------------
!
      CALL T2D_FINALIZE(.TRUE.,IERR)
      CALL CHECK_CALL(IERR, 'T2D_FINALIZE')
!
!-----------------------------------------------------------------------
!
      STOP 0
      END
