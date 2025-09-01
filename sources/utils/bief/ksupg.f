!> @brief COMPUTES A VECTOR, USED BY THE METHOD:
!!        STREAMLINE UPWIND PETROV GALERKIN (SUPG)
!!        WITH AN OFF-CENTERING OF 1.
!!
!! @verbatim
!!                    DX   U
!!             KX = -----------
!!                   2 NORM(U)
!!                    DY   V
!!             KY = -----------
!!                   2 NORM(U)
!! @endverbatim
!!
!! @param[in,out] KX   FIRST COMPONENT OF RESULTING VECTOR
!! @param[in,out] KY   SECOND COMPONENT OF RESULTING VECTOR
!! @param[in]     XMUL MULTIPLICATION COEFICIENT
!! @param[in]     U    FIRST COMPONENT OF VELOCITY
!! @param[in]     V    SECOND COMPONENT OF VELOCITY
!! @param[in]     MESH MESH STRUCTURE
      SUBROUTINE KSUPG
     &(KX,KY,XMUL,U,V,MESH)
!
      USE BIEF, EX_KSUPG => KSUPG
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: KX,KY
      TYPE(BIEF_OBJ), INTENT(IN)    :: U,V
!
      DOUBLE PRECISION, INTENT(IN)  :: XMUL
!
!-----------------------------------------------------------------------
!
      IF(U%ELM.EQ.11.OR.U%ELM.EQ.12.OR.U%ELM.EQ.13) THEN
!
        CALL KSPG11(KX%R,KY%R,MESH%XEL%R,MESH%YEL%R,U%R,V%R,
     &              MESH%IKLE%I,MESH%NELEM,MESH%NELMAX,XMUL)
!
!  ELEMENT NOT IMPLEMENTED: ERROR
!
      ELSE
        WRITE(LU,101) U%ELM
101     FORMAT(1X,'KSUPG (BIEF): U%ELM = ',1I6,' ELEMENT NOT AVAILABLE')
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
