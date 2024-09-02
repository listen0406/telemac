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
!+      SWMM is written in C++. This file has an equivalent
!+        'interface_swmm.c' within the optionals of the TELEMAC
!+        system. This pair of C++ and Fortran interfaces provides
!+        a link between the TELEMAC Fortran subroutines and the
!+        principal C++ functions of SWMM.
!
!history  D.TINGYU, Z.YUE, Z.LU (YUANSUAN), S.E.BOURBAN (EDF)
!+        20/01/2024
!+        V8P5
!+    First implementation for a tight integration within TELEMAC.
!+    The coupling SWMM-TELEMAC is carried out at the time step level.
!
!history  D.TINGYU, Z.YUE, Z.LU (YUANSUAN), S.E.BOURBAN (EDF)
!+        21/08/2024
!+        V9P0
!+    Integration of the coupling mechanism within the newly
!+      developed framework of 'obstacles'.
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
        SUBROUTINE SWMM_REPORT
     &             ()
     &             BIND(C, NAME='swmm_report')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        END SUBROUTINE SWMM_REPORT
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
        DOUBLE PRECISION FUNCTION GET_NEWDEPTH
     &           (I)
     &           BIND(C, NAME='telemac_get_newdepth')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        INTEGER(C_INT) :: I
        END FUNCTION GET_NEWDEPTH
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        DOUBLE PRECISION FUNCTION GET_FULLDEPTH
     &           (I)
     &           BIND(C, NAME='telemac_get_fulldepth')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        INTEGER(C_INT) :: I
        END FUNCTION GET_FULLDEPTH
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        DOUBLE PRECISION FUNCTION GET_OVERFLOW
     &           (I)
     &           BIND(C, NAME='telemac_get_overflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        INTEGER(C_INT) :: I
        END FUNCTION GET_OVERFLOW
      END INTERFACE
!
!=======================================================================
!
      INTERFACE
        SUBROUTINE SET_TIMESTEPS
     &           (DT)
     &           BIND(C, NAME='telemac_set_timesteps')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        DOUBLE PRECISION :: DT
        END SUBROUTINE SET_TIMESTEPS
      END INTERFACE
!
!-----------------------------------------------------------------------
!
      INTERFACE
        SUBROUTINE SET_INFLOW
     &             (I,Q)
     &             BIND(C, NAME='telemac_set_inflow')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        INTEGER(C_INT) :: I
        DOUBLE PRECISION :: Q
        END SUBROUTINE SET_INFLOW
      END INTERFACE
!
!=======================================================================
!
      INTERFACE
        INTEGER(C_INT) FUNCTION FROM_NAME_GET_NUM
     &           (NAME)
     &           BIND(C, NAME='telemac_from_name_get_num')
        USE, INTRINSIC :: ISO_C_BINDING
        IMPLICIT NONE
        CHARACTER(LEN=1), INTENT(IN) :: NAME
        END FUNCTION FROM_NAME_GET_NUM
      END INTERFACE
!
!
!***********************************************************************
!
      END MODULE INTERFACE_SWMM

