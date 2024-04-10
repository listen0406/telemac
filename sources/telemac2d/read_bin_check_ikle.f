!                   ******************************
                    SUBROUTINE READ_BIN_CHECK_IKLE
!                   ******************************
!
     &(IKLE,NPOINBND,MESH,NPTFR)
!
!***********************************************************************
! TELEMAC3D   V7P2                                        02/09/2016
!***********************************************************************
!
!brief    CHECKS IF THE NODES IN BINARY BOUNDARY FILE ARE ON THE BOUNDARY
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE           |-->| NODE NUMBERS ON THE BOUNDARY
!| NPOINBND       |-->| NUMBER OF POINTS IN BINARY BOUNDARY FILE
!| NPFTR          |-->| NUMBER OF BOUNDARY POINTS
!| MESH           |-->| THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_HERMES

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)       :: NPOINBND,NPTFR
      INTEGER         , INTENT(IN)       :: IKLE(NPOINBND)
      TYPE(BIEF_MESH),  INTENT(IN)       :: MESH

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES RELATIVE TO THE BINARY FILE
      INTEGER :: I,J,IERR,ITMP
      INTEGER, ALLOCATABLE ::  IKLE_LOC(:)
      LOGICAL :: ISOBC, ISERR
!
!-----------------------------------------------------------------------

      ALLOCATE(IKLE_LOC(NPOINBND),STAT=IERR)
      IKLE_LOC = 0
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ2D: IKLE_LOC")
      !LOOK UP THE LOCAL NODE NUMBER
      IF (NCSIZE.GT.1) THEN
        DO I=1,NPOINBND
          DO J=1,NPTFR
            ITMP = MESH%KNOLG%I(MESH%NBOR%I(J))
            IF (IKLE_LOC(I).EQ.ITMP) THEN
              IKLE_LOC(I) = IKLE(I)
              EXIT
              ENDIF
           ENDDO
        ENDDO
      ELSE
        !JUST COPY IN SERIAL
        DO I=1,NPOINBND
          IKLE_LOC(I) = IKLE(I)
        ENDDO
      ENDIF

      ISOBC = .FALSE.
      ISERR = .FALSE.
      DO J= 1,NPOINBND
        !DO NOT CHECK IKLE ==0; NOT ON THIS PROCESSOR
        IF (IKLE_LOC(J).EQ.0) THEN
          CYCLE
        ENDIF
        DO I =1,NPTFR
          !POINTS ARE THE SAME
          IF (MESH%NBOR%I(I).EQ.IKLE_LOC(J)) THEN
            ISOBC = .TRUE.
            EXIT
          ENDIF
        ENDDO
        !NO POINT FOUND
        IF (.NOT.ISOBC) THEN
          WRITE(LU,*) 'NODE ',IKLE(J), 'IS NOT ON THE BOUNDARY!'
          ISERR = .TRUE.
        ENDIF
      ENDDO
      !FINALIZE
      DEALLOCATE(IKLE_LOC)
      IF (ISERR) THEN
        CALL PLANTE(1)
      ENDIF

      RETURN
      END
