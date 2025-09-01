!> @brief WRITES TO RESULT OR LISTING FILE.
!!
!! @param[in]     FORMAT_RES FORMAT OF RESULT FILE
!! @param[in]     VARSOR     BLOCK WITH VARIABLES TO BE PRINTED OR COPIED
!! @param[in]     N          NUMBER OF POINTS IN THE MESH
!! @param[in]     NRES       LOGICAL UNIT OF THE RESULTS FILE
!! @param[in]     AT
!! @param[in]     LT
!! @param[in]     LISPRD     LISTING PRINTOUT PERIOD
!! @param[in]     LEOPRD     GRAPHIC PRINTOUT PERIOD
!! @param[in]     SORLEO     ARRAY OF LOGICAL SAYING IF VARIABLES MUST BE PUT
!!                           IN THE RESULTS FILE
!! @param[in]     SORIMP     ARRAY OF LOGICAL SAYING IF VARIABLES MUST BE PUT
!!                           IN THE LISTING
!! @param[in]     MAXVAR     MAXIMUM OF VARIABLES IN THE FILE
!! @param[in]     TEXTE      NAMES AND UNITS OF VARIABLES
!! @param[in]     PTINIG     NUMBER OF FIRST TIME STEP FOR GRAPHIC PRINTOUTS
!! @param[in]     PTINIL     NUMBER OF FIRST TIME STEP FOR LISTING PRINTOUTS
!! @param[in]     MESH       MESH STRUCTURE
!! @param[in]     IIMP       LOGICAL FOR LISTING OUTPUTS
!! @param[in]     ILEO       LOGICAL FOR GRAPHICAL OUTPUTS
!! @param[in]     COMPGRAPH  COUNTER FOR FV GRAPHICAL OUTPUTS
      SUBROUTINE BIEF_DESIMP
     &(FORMAT_RES,VARSOR,N,NRES,AT,LT,LISPRD,LEOPRD,
     & SORLEO,SORIMP,MAXVAR,TEXTE,PTINIG,PTINIL,MESH,
     & IIMP,ILEO,COMPGRAPH)
!
      USE BIEF, EX_BIEF_DESIMP => BIEF_DESIMP
      USE INTERFACE_HERMES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ)   , INTENT(IN) :: VARSOR
      CHARACTER(LEN=8) , INTENT(IN) :: FORMAT_RES
      INTEGER          , INTENT(IN) :: NRES,LT,LISPRD,LEOPRD
      INTEGER          , INTENT(IN) :: PTINIG,PTINIL,N
      INTEGER          , INTENT(IN) :: MAXVAR
      DOUBLE PRECISION , INTENT(IN) :: AT
      CHARACTER(LEN=32), INTENT(IN) :: TEXTE(*)
      LOGICAL          , INTENT(IN) :: SORLEO(MAXVAR),SORIMP(MAXVAR)
      TYPE(BIEF_MESH)  , INTENT(IN), OPTIONAL :: MESH
      LOGICAL          , INTENT(IN), OPTIONAL :: IIMP,ILEO
      INTEGER          , INTENT(IN), OPTIONAL :: COMPGRAPH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER LTT,K
!
      LOGICAL LEO,IMP
!
!-----------------------------------------------------------------------
!
! LOGICAL THAT DEFINE THE OUTPUTS
!
      IMP=.FALSE.
      LEO=.FALSE.
      LTT=(LT/LISPRD)*LISPRD
      IF(LT.EQ.LTT.AND.LT.GE.PTINIL) IMP=.TRUE.
      LTT=(LT/LEOPRD)*LEOPRD
      IF(LT.EQ.LTT.AND.LT.GE.PTINIG) LEO=.TRUE.
      IF(LT.EQ.0) LEO=.TRUE.
      IF(PRESENT(IIMP))IMP=IIMP
      IF(PRESENT(ILEO))LEO=ILEO
!
!-----------------------------------------------------------------------
!
      IF(LEO) THEN
!
!       COUNTERS FOR TELEMAC2D
        IF(PRESENT(COMPGRAPH))THEN
          LTT=COMPGRAPH
        ELSE
!       COUNTERS FOR OTHER CODES
          LTT = (LT-PTINIG)/LEOPRD
        ! In case the starting point is not at lt.eq.0 but later
        !  we still write the timestep 0 so we need to increment LTT
          IF(PTINIG.NE.0) LTT = LTT + 1
          IF(LT.EQ.0) LTT = 0
        ENDIF
!
        IF(PRESENT(MESH)) THEN
          CALL WRITE_DATA(FORMAT_RES,NRES,MAXVAR,AT,LTT,SORLEO,
     &                    TEXTE,VARSOR,N,MESH)
        ELSE
          CALL WRITE_DATA(FORMAT_RES,NRES,MAXVAR,AT,LTT,SORLEO,
     &                    TEXTE,VARSOR,N)
        ENDIF
      ENDIF
!
! TO LISTING FILE
!
      IF(IMP) THEN
        DO K=1,MAXVAR
          IF(SORIMP(K)) THEN
            IF(ASSOCIATED(VARSOR%ADR(K)%P%R)) THEN
              CALL IMPVEC(VARSOR%ADR(K)%P%R,TEXTE(K),N)
            ELSE
              WRITE(LU,*) 'DESIMP: VARIABLE NUMBER: ',K
              WRITE(LU,*) '        NOT OR NOT WELL ALLOCATED'
              WRITE(LU,*) '        OR POINTER NOT ASSOCIATED '
!             CALL PLANTE(1)
!             STOP
            ENDIF
          ENDIF
        ENDDO
      ENDIF
!
!=======================================================================
!
      RETURN
      END
