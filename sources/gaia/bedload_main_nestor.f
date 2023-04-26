!                 ****************************
                  SUBROUTINE BEDLOAD_MAIN_NESTOR
!                 ****************************
!
     &(NPOIN,T8,XMVS0,NSICLA)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Main subroutine for the bedload transport.
!!       Update of sand mass due to bedload transport.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA, ONLY : NSAND,
     &              EVCL_MB,
     &              NESTOR,XKV0,VOLU2D,MASSNESTOR,
     &              NMUD,NUM_ISAND_ICLA,NUM_IMUD_ICLA
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY: P_SUM
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN)    :: NPOIN, NSICLA
      DOUBLE PRECISION, INTENT(IN)    :: XMVS0(NSICLA)
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: T8
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPOIN,ICLA,IMUD,ISAND, K
!
!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!
!
!
!
!============  run Nestor ==============================================!
!
      IF(NESTOR) THEN
        IF(NSAND.GT.0) THEN
          MASSNESTOR = 0.D0
          DO IPOIN=1,NPOIN
            DO ISAND=1,NSAND
              K = NUM_ISAND_ICLA(ISAND)
              MASSNESTOR(K) = MASSNESTOR(K) +
     &         EVCL_MB%ADR(K)%P%R(IPOIN) *VOLU2D%R(IPOIN)
            ENDDO
          ENDDO
        ENDIF
        IF(NMUD.GT.0) THEN
          DO IPOIN=1,NPOIN
            DO IMUD=1,NMUD
              K = NUM_IMUD_ICLA(IMUD)
              MASSNESTOR(K) = MASSNESTOR(K) +
     &         EVCL_MB%ADR(K)%P%R(IPOIN) *VOLU2D%R(IPOIN)
            ENDDO
          ENDDO
        ENDIF
        IF(NCSIZE.GT.1) THEN
          DO ICLA=1,NSICLA
            MASSNESTOR(ICLA) = P_SUM(MASSNESTOR(ICLA))
          ENDDO
        ENDIF
!
        CALL NESTOR_INTERFACE_GAIA(2,123,XMVS0,XKV0(1),VOLU2D)
!
        IF(NSAND.GT.0) THEN
          T8%R = 0.D0
          DO IPOIN=1,NPOIN
            DO ISAND=1,NSAND
              K = NUM_ISAND_ICLA(ISAND)
              T8%R(K) = T8%R(K) +
     &         EVCL_MB%ADR(K)%P%R(IPOIN) *VOLU2D%R(IPOIN)
            ENDDO
          ENDDO
        ENDIF
        IF(NMUD.GT.0) THEN
          DO IPOIN=1,NPOIN
            DO IMUD=1,NMUD
              K = NUM_IMUD_ICLA(IMUD)
              T8%R(K) = T8%R(K) +
     &         EVCL_MB%ADR(K)%P%R(IPOIN) *VOLU2D%R(IPOIN)
            ENDDO
          ENDDO
        ENDIF
        IF(NCSIZE.GT.0) THEN
          DO ICLA = 1,NSICLA
            T8%R(ICLA) = P_SUM(T8%R(ICLA))
            MASSNESTOR(ICLA) = T8%R(ICLA) - MASSNESTOR(ICLA)
          END DO
        ENDIF
      ENDIF
!
!
!======================================================================!
!======================================================================!
!
      RETURN
      END
