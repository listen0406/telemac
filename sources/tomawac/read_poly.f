!                   **********************
                    SUBROUTINE READ_POLY(WACF01,NPOLY,NSOM,XSOM,YSOM)
!                   **********************
!***********************************************************************
! TOMAWAC   V8P4
!***********************************************************************
!     READ A LIST OF POLYGONES IN AN ASCII FILE (I2S FORMAT) to define
!     zones
!     The area is the whole domain if no file is given.
!***********************************************************************
      USE BIEF_DEF, ONLY : BIEF_FILE
      USE DECLARATIONS_TOMAWAC, ONLY: NPOIN2, X, Y
      IMPLICIT NONE
      TYPE(BIEF_FILE), TARGET,INTENT(IN) :: WACF01
      INTEGER, INTENT(INOUT):: NPOLY
      INTEGER, ALLOCATABLE, INTENT(OUT),DIMENSION(:) :: NSOM
      DOUBLE PRECISION, ALLOCATABLE, INTENT(INOUT):: XSOM(:,:),YSOM(:,:)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

      INTEGER I,J,NMAX,FILEID
      DOUBLE PRECISION XMIN,YMIN,XMAX,YMAX
      DOUBLE PRECISION, PARAMETER :: EPSIL=1.D-8
      
      IF (WACF01%NAME.NE.' ') THEN
        FILEID=WACF01%LU
        REWIND FILEID
        READ(FILEID, *) NPOLY
        ALLOCATE(NSOM(NPOLY))
        READ(FILEID,*) NSOM
        NMAX=0
        DO I=1,NPOLY
          IF (NSOM(I).GT.NMAX) NMAX=NSOM(I)
        ENDDO
        ALLOCATE(XSOM(NMAX,NPOLY))
        ALLOCATE(YSOM(NMAX,NPOLY))
        DO I=1,NPOLY
          DO J=1,NSOM(I)
            READ(FILEID,*) XSOM(J,I),YSOM(J,I)
          ENDDO
        ENDDO
      ELSE
        NPOLY=1
        ALLOCATE(NSOM(NPOLY))
        NSOM(1)=4
        ALLOCATE(XSOM(4,NPOLY))
        ALLOCATE(YSOM(4,NPOLY))
        XMIN=1.D308
        YMIN=1.D308
        XMAX=-1.D308
        YMAX=-1.D308
        DO I=1,NPOIN2
          IF (X(I).LT.XMIN) XMIN=X(I)
          IF (X(I).GT.XMAX) XMAX=X(I)
          IF (Y(I).LT.YMIN) YMIN=Y(I)
          IF (Y(I).GT.YMAX) YMAX=Y(I)
        ENDDO
        XSOM(1,1)=XMIN-EPSIL
        XSOM(2,1)=XMIN-EPSIL
        XSOM(3,1)=XMAX+EPSIL
        XSOM(4,1)=XMAX+EPSIL
        YSOM(1,1)=YMIN-EPSIL
        YSOM(2,1)=YMAX+EPSIL
        YSOM(3,1)=YMAX+EPSIL
        YSOM(4,1)=YMIN-EPSIL
      ENDIF  
      RETURN
      END
