!                    ********************
                     PROGRAM HOMERE_GRETEL
!                    ********************
!
!
!***********************************************************************
! PARALLEL   V6P2                                   21/08/2010
!***********************************************************************
!
!brief    MERGES THE RESULTS OF A PARALLEL COMPUTATION
!+                TO WRITE A SINGLE FILE IN SELAFIN FORMAT.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
      INTEGER LNG,LU
      INTEGER LI
      COMMON/INFO/LNG,LU
!
!-------------------------------------------------------------------------
!
      LOGICAL IS
      CHARACTER(LEN=250) :: GEO
      CHARACTER(LEN=250) :: RES
      INTEGER            :: NPROC
      
!
!-------------------------------------------------------------------------
!
      LI=5
      LU=6
      LNG=2
!
      WRITE(LU,*) 'I AM GRETEL FROM BAW HAMBURG'
      WRITE(LU,*) 'REINCARNATED BY HOLGER WEILBEER'
      WRITE(LU,*) 'ON 20TH FEBRUARY 2003'
      WRITE(LU,*)
!
      WRITE (LU, ADVANCE='NO',
     &    FMT='(/,'' GLOBAL GEOMETRY FILE: '')')
      READ(LI,*) GEO
!
      WRITE(LU, ADVANCE='NO', FMT='(/,'' RESULT FILE: '')')
      READ(LI,*) RES
!
      WRITE (LU,ADVANCE='NO',FMT='(/,'' NUMBER OF PROCESSORS: '')')
      READ (LI,*) NPROC
      WRITE (LU,*) ' '
!
      INQUIRE (FILE=GEO,EXIST=IS)
      IF(.NOT.IS) THEN
        WRITE (LU,*) 'FILE DOES NOT EXIST: ', GEO
        CALL PLANTE(1)
        STOP
      ENDIF
!
      INQUIRE (FILE=RES,EXIST=IS)
      IF(.NOT.IS) THEN
        WRITE (LU,*) 'FILE DOES NOT EXIST: ', RES
        CALL PLANTE(1)
        STOP
      ENDIF
!
      CALL GRETEL_AUTOP(GEO,RES,NPROC)
!
      STOP 0
      END PROGRAM
