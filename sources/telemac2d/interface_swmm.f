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
      USE, INTRINSIC :: ISO_C_BINDING
!
!=======================================================================
!
      INTERFACE
        SUBROUTINE SWMM_OPEN
     &             (INP_FILE,RPT_FILE,OUT_FILE)
     &             BIND(C, NAME='swmm_open')
        IMPLICIT NONE
        CHARACTER, INTENT(IN) :: INP_FILE,RPT_FILE,OUT_FILE
        END SUBROUTINE SWMM_OPEN
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SWMM_START
     &             (VRAI)
     &             BIND(C, NAME='swmm_start')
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
        IMPLICIT NONE
        END SUBROUTINE SWMM_CLOSE
      END INTERFACE
!
!-----------------------------------------------------------------------
!
!     new sub created
!     subroutine swmm_test() bind(c, name='swmm_test') ! call the function in C by its name "swmm_start"
!     end subroutine swmm_test
!
!     subroutine print_hello(tt) bind(c, name='Hello') ! 引号里面是c里的名字
!     end subroutine print_hello
!
!-----------------------------------------------------------------------
!
      END MODULE INTERFACE_SWMM

