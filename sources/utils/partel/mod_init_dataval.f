      MODULE MOD_INIT_DATAVAL
!
              IMPLICIT NONE
!
              CONTAINS
!> @brief Initialisation of data values
!!
!! @param[out]    DATAVAL   DATA ARRAY
!! @param[in]     NPOIN     Number of points
!! @param[in]     NVAR      Number of variables
!! @param[in]     NTIMESTEP Number of time steps
!! @param[in]     FFORMAT   File format
!! @param[in]     NINP      Index of the file
!! @param[in]     VARIABLE  Name of the variables
      SUBROUTINE INIT_DATAVAL
     & (DATAVAL, NPOIN, NVAR, NTIMESTEP, FFORMAT, NINP, VARIABLE)
!
        DOUBLE PRECISION, ALLOCATABLE, INTENT(OUT) :: DATAVAL(:,:,:)
        INTEGER, INTENT(IN) :: NPOIN, NVAR, NTIMESTEP, NINP
        CHARACTER(LEN=32), ALLOCATABLE, INTENT(IN) :: VARIABLE(:)
        CHARACTER(LEN=8), INTENT(IN) :: FFORMAT
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
        INTEGER :: IERR, ITIME, IVAR
!
        ALLOCATE(DATAVAL(NPOIN,NVAR,NTIMESTEP),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'PARTEL:DATAVAL')
!
        DO ITIME=1,NTIMESTEP
          DO IVAR=1,NVAR
            ! READING VARIABLE VALUE FOR TIME ITIME-1 ON INPUT FILE
            CALL GET_DATA_VALUE(FFORMAT,NINP,ITIME-1,
     &        VARIABLE(IVAR)(1:16),DATAVAL(:,IVAR,ITIME),NPOIN,IERR)
            CALL CHECK_CALL(IERR,'PARTEL:GET_DATA_VALUE:NINP')
          END DO
        END DO
      END SUBROUTINE
!
      END MODULE MOD_INIT_DATAVAL
