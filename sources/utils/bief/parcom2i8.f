!> @brief COMPLEMENTS A VECTOR OF I8 INTEGERS AT THE INTERFACES BETWEEN
!!        SUB-DOMAINS.
!!        X CAN BE A BLOCK OF VECTORS. IN THIS CASE, ALL THE
!!        VECTORS IN THE BLOCK ARE TREATED.
!!
!! @warning IF THE VECTORS HAVE A SECOND DIMENSION, IT IS
!!          IGNORED FOR THE TIME BEING
!!
!! @param[in,out] X1    INTEGER VECTOR TO BE COMPLETED
!! @param[in,out] X2    INTEGER VECTOR TO BE COMPLETED
!! @param[in,out] X3    INTEGER VECTOR TO BE COMPLETED
!! @param[in]     NPOIN NUMBER OF POINTS
!! @param[in,out] NPLAN NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     ICOM  COMMUNICATION MODE
!!                      = 1 : VALUE WITH MAXIMUM ABSOLUTE VALUE TAKEN
!!                      = 2 : CONTRIBUTIONS ADDED
!!                      = 3 : MAXIMUM CONTRIBUTION RETAINED
!!                      = 4 : MINIMUM CONTRIBUTION RETAINED
!! @param[in]     IAN   NUMBER OF VECTORS TO BE CONDIDERED (1, 2 OR 3)
!! @param[in,out] MESH  MESH STRUCTURE
      SUBROUTINE PARCOM2I8
     &( X1 , X2 , X3 , NPOIN , NPLAN , ICOM , IAN , MESH )
!
      USE BIEF, EX_PARCOM2I8 => PARCOM2I8
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER, INTENT(IN) :: ICOM,NPOIN,NPLAN,IAN
!
!     STRUCTURES: VECTORS OR BLOCKS
!
      TYPE(BIEF_MESH) , INTENT(INOUT) :: MESH
      INTEGER(KIND=K8), INTENT(INOUT) :: X1(NPOIN,NPLAN)
      INTEGER(KIND=K8), INTENT(INOUT) :: X2(NPOIN,NPLAN)
      INTEGER(KIND=K8), INTENT(INOUT) :: X3(NPOIN,NPLAN)
!
!-----------------------------------------------------------------------
!
      CALL PARACOI8(X1,X2,X3,NPOIN,ICOM,IAN,NPLAN,
     &              MESH%NB_NEIGHB,MESH%NB_NEIGHB_PT%I,MESH%LIST_SEND%I,
     &              MESH%NH_COM%I,MESH%NH_COM%DIM1,MESH%BUF_SENDI8,
     &              MESH%BUF_RECVI8,MESH%BUF_SEND%DIM1)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
