!> @brief CHECKS VERTICAL SORTING PROFILE TO BE STEADY IN PRO_D
!!
!! @param[in]     J Index of a point in mesh
      SUBROUTINE CVSP_CHECK_STEADY
     &(J)
!
      USE DECLARATIONS_GAIA

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: J
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  K, JG
      DOUBLE PRECISION AT
!
!-----------------------------------------------------------------------
!
      JG = J
      IF(NCSIZE > 1) JG = MESH%KNOLG%I(J)
!
      AT = DT*LT/PERCOU
!
!-----------------------------------------------------------------------
!
      DO K=1,PRO_MAX(J)-1
        IF((PRO_D(J,K+1,1) - PRO_D(J,K,1)).LT.0.D0) THEN
          WRITE(LU,*) 'ERR: UNSTEADY VSP! ,J,K,AT',
     &      JG, K, AT, PRO_D(J,K+1,1), PRO_D(J,K,1),PRO_MAX(J)
          CALL CVSP_P('./','UNSTEADY_',JG)
          CALL LAYERS_P('./','UNSTEADY_', JG)
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE

