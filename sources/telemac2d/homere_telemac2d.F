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
      logical :: computation_ended = .false.
      integer :: nit_ori = 0
      double precision :: dt_ori = 0.D0

      integer :: ierr = -1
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
      call check_call(ierr, 't2d_read_case')
!
!-----------------------------------------------------------------------
!
      CALL T2D_ALLOCATION(.FALSE.,IERR)
      call check_call(ierr, 't2d_allocation')
!
!-----------------------------------------------------------------------
!
      CALL T2D_INIT(IERR)
      call check_call(ierr, 't2d_init')

      !TODO : change in telemac2d_init so that duree is always computed
      !(maybe in lecdon)
      if(tmax.eq.0.d0) then
        if(duree.eq.0) then
          tmax = at0 + dt*nit
        else
          tmax = at0 + duree
        endif
      endif
!
!-----------------------------------------------------------------------
!
      DO WHILE(.not.T2D_COMPUTATION_ENDED())

        CALL T2D_STEP(ierr)
        call check_call(ierr, 't2d_step')

        CALL T2D_WRITE_RES(ierr)
        call check_call(ierr, 't2d_write_res')

      ENDDO
!
!-----------------------------------------------------------------------
!
      call t2d_finalize(.TRUE.,ierr)
      call check_call(ierr, 't2d_finalize')
!
!-----------------------------------------------------------------------
!
      STOP 0
      END
