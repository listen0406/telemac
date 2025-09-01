!> @brief WRITES DATA VALUES ON A MESH INTO THE DATA FILE OF THE
!!        GIVEN FILE FORMAT.
!!
!! @details
!! DATA VALUES ARE STORED IN A BIEF_OBJ BLOCK (BVARSOR),
!! AND THE LOGICAL OUTVAR INDICATES FOR EACH VARIABLE IF
!! WE SHOULD PRINT IT OUT OR NOT.
!!
!! @param[in]     FFORMAT  FILE FORMAT
!! @param[in]     FILERES  LOGICAL UNIT OF FILE
!! @param[in]     NVARS    NUMBER OF VARIABLES
!! @param[in]     TIME     TIME
!! @param[in]     TIMESTEP TIME STEP (INTEGER), NOT DT
!! @param[in]     OUTVAR   VARIABLES TO BE PUT IN THE FILE
!! @param[in]     NOMVAR   NAME OF VARIABLES
!! @param[in]     BVARSOR  BIEF BLOCK CONTAINING THE VARIABLES VARIABLES
!! @param[in]     N        NUMBER OF VALUES (MAY BE DIFFERENT FROM
!!                         THE NUMBER OF DEGREES OF FREEDOM, E.G. FOR
!!                         QUADRATIC ELEMENTS ONLY THE LINEAR VALUES
!!                         ARE EXITED)
!! @param[in]     MESH     MESH STRUCTURE
      SUBROUTINE WRITE_DATA
     &(FFORMAT,FILERES,NVARS,TIME,TIMESTEP,OUTVAR,NOMVAR,BVARSOR,N,MESH)
!
      USE BIEF, EX_WRITE_DATA => WRITE_DATA
      USE INTERFACE_HERMES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8), INTENT(IN)           :: FFORMAT
      INTEGER,          INTENT(IN)           :: FILERES,N
      INTEGER,          INTENT(IN)           :: NVARS
      DOUBLE PRECISION, INTENT(IN)           :: TIME
      INTEGER,          INTENT(IN)           :: TIMESTEP
      CHARACTER(LEN=32),DIMENSION(NVARS), INTENT(IN) :: NOMVAR
      LOGICAL, DIMENSION(NVARS), INTENT(IN)  :: OUTVAR
      TYPE(BIEF_OBJ),   INTENT(IN)           :: BVARSOR
      TYPE(BIEF_MESH),  INTENT(IN), OPTIONAL :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL :: FIRST_VAR
      INTEGER :: I,IERR, NPT, NB_DIM
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: COORD
      CHARACTER(LEN=32) :: VAR_NAME
!
!-----------------------------------------------------------------------
!
      ! CONSTRUCT COORDINATES TABLE
      IF(PRESENT(MESH)) THEN
        ! SET VARIABLES
        NPT    = MESH%NPOIN
        NB_DIM = MESH%DIM1
        ! SET COORDINATES
        ALLOCATE(COORD(NB_DIM*NPT))
        DO I=1,NPT
          COORD(I)     = MESH%X%R(I)
          COORD(I+NPT) = MESH%Y%R(I)
          IF(NB_DIM.EQ.3) COORD(I+2*NPT) = MESH%Z%R(I)
        ENDDO
        ! UPDATE COORDINATES IN 3D RES FILES
        CALL UPDATE_DATA_MESH(FFORMAT,FILERES,TIME,TIMESTEP,
     &                        NB_DIM,NPT,COORD,IERR)
        DEALLOCATE(COORD)
      ENDIF
!
      ! LOOP ON ALL THE VARIABLES
      FIRST_VAR = .TRUE.
      DO I=1,NVARS
        ! IF THE VARIABLE MUST BE WRITTEN
        IF(OUTVAR(I)) THEN
          IF(ASSOCIATED(BVARSOR%ADR(I)%P%R)) THEN
            VAR_NAME = NOMVAR(I)
            CALL ADD_DATA(FFORMAT,FILERES,VAR_NAME,TIME,TIMESTEP,
     &                    FIRST_VAR,BVARSOR%ADR(I)%P%R,N,IERR)
            CALL CHECK_CALL(IERR,'WRITE_DATASET:ADD_DATA')
            FIRST_VAR = .FALSE.
          ELSE
            WRITE(LU,*) 'WRITE_DATA: VARIABLE NO: ',I
            WRITE(LU,*) '        NOT OR NOT WELL ALLOCATED'
            WRITE(LU,*) '        OR POINTER NOT ASSOCIATED '
          ENDIF
        ENDIF
      ENDDO

!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
