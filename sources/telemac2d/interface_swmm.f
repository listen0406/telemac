!                     *********************
                      MODULE INTERFACE_SWMM
!                     *********************
!
!
!***********************************************************************
!  SWMM V8P5
!***********************************************************************
!
!brief
!+      Principal interface with the open source software SWMM
!+        from the US-EPA (Storm Water Management Model), which
!+        predicts runoff quantity and quality from drainage systems
!+      SWMM is written in C++. The TELEMAC module SWMM provides
!+        Fortran interfaces to the main C++ function of SWMM.
!
!history  DYLAN (YUANSUAN), CELINE (YUANSUAN), S.E.BOURBAN (EDF)
!+        20/01/2024
!+        V8P5
!+    First version for testing calls to SWMM in a stand alone mode,
!+      and then quickly moving on to the tight coupling with TELEMAC
!
!=======================================================================
!
!     DEFINITION OF C-INTERFACES WITH SWMM
!
!=======================================================================
!
      INTERFACE
        SUBROUTINE SWMM_OPEN
     &             (INP_FILE,RPT_FILE,OUT_FILE)
     &             BIND(C, NAME='swmm_open')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1), INTENT(IN) :: INP_FILE,RPT_FILE,OUT_FILE
        END SUBROUTINE SWMM_OPEN
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SWMM_START
     &             (VRAI)
     &             BIND(C, NAME='swmm_start')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        LOGICAL, INTENT(IN) :: VRAI   ! INOUT ??
        END SUBROUTINE SWMM_START
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SWMM_STEP
     &             (TIME)
     &             BIND(C, NAME='swmm_step')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        DOUBLE PRECISION, INTENT(INOUT) :: TIME
        END SUBROUTINE SWMM_STEP
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SWMM_END
     &             ()
     &             BIND(C, NAME='swmm_end')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        END SUBROUTINE SWMM_END
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SWMM_CLOSE
     &             ()
     &             BIND(C, NAME='swmm_close')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        END SUBROUTINE SWMM_CLOSE
      END INTERFACE
!
!=======================================================================
!
      INTERFACE
      REAL FUNCTION GET_NEWDEPTH
     &           (I)
     &           BIND(C, NAME='get_newdepth')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_NEWDEPTH
      END INTERFACE
!
!-----------------------------------------------------------------------
!
!     new sub created
!     subroutine swmm_test() bind(c, name='swmm_test')
! call the function in C by its name "swmm_start"
!     end subroutine swmm_test
!
!     subroutine print_hello(tt) bind(c, name='Hello')
!     end subroutine print_hello
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_OVERFLOW
     &           (I)
     &           BIND(C, NAME='get_overflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_OVERFLOW
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_INFLOW
     &           (I)
     &           BIND(C, NAME='get_inflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_INFLOW
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_OUTFLOW
     &           (I)
     &           BIND(C, NAME='get_outflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_OUTFLOW
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_OLDNETINFLOW
     &           (I)
     &           BIND(C, NAME='get_oldnetinflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_OLDNETINFLOW
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_HJUNC
     &           (I)
     &           BIND(C, NAME='get_Hjunc')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_HJUNC
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SET_INFLOW
     &             (I,Q)
     &             BIND(C, NAME='set_inflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        REAL :: Q
        END SUBROUTINE SET_INFLOW
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_TIMESTEPS
     &           ()
     &           BIND(C, NAME='get_TimeSteps')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        END FUNCTION GET_TIMESTEPS
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
      REAL FUNCTION GET_PAREA
     &           (I)
     &           BIND(C, NAME='get_Parea')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1) :: I
        END FUNCTION GET_PAREA
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SET_TIMESTEPS
     &             (I)
     &             BIND(C, NAME='set_TimeSteps')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        INTEGER(C_INT) :: I
        END SUBROUTINE SET_TIMESTEPS
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      END MODULE INTERFACE_SWMM

