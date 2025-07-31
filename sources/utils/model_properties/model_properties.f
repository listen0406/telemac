!                   ***********************
                    MODULE MODEL_PROPERTIES
!                   ***********************
!
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!brief    INTERFACES OF BIEF PUBLIC SUBROUTINES
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTERFACE
!
!------------------------------------------------------------------------
!
!     DEFINITION OF INTERFACES
!
        SUBROUTINE BIEF_ALLMAT(MAT,NOM,IELM1,IELM2,CFG,
     &                         TYPDIA,TYPEXT,MESH)
          USE BIEF_DEF
          USE DECLARATIONS_SPECIAL
          IMPLICIT NONE
          TYPE(BIEF_OBJ), INTENT(INOUT) :: MAT
          INTEGER, INTENT(IN)           :: IELM1,IELM2,CFG(2)
          CHARACTER(LEN=1), INTENT(IN)  :: TYPDIA,TYPEXT
          CHARACTER(LEN=6), INTENT(IN)  :: NOM
          TYPE(BIEF_MESH) , INTENT(IN)  :: MESH
        END SUBROUTINE
!
!=======================================================================
!
      END MODULE BIEF
