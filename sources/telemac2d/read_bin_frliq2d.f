!                   ***************************
                    SUBROUTINE READ_BIN_FRLIQ2D
!                   ***************************
!
     &(Q,VARNAME,AT,FOUND,MESH,THEFILE,NPOIN,NPTFR,NUMLIQ)
!
!***********************************************************************
! TELEMAC3D   V7P2                                        02/09/2016
!***********************************************************************
!
!brief    READS AND INTERPOLATES VALUES FROM A BINARY BOUNDARY DATA
!+        FILE, AS A 2D OR 3D SPECIAL BINARY FILE.
!+        INTERPOLATION IS DONE IN TIME
!+        ASSUMES THAT IKLE (BND) HAS THE GLOBAL NODE NUMBER WHETHER
!+        SIMULATION IS IN SERIAL OR PARALLEL MODE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| TIME IN SECONDS
!| FFORMAT        |-->| FORMAT OF THE FILE
!| NFIC           |-->| LOGICAL UNIT OF FILE
!| Q              |<--| VARIABLE READ AND INTERPOLATED
!| FOUND          |<--| IF FALSE: VARIABLE NOT FOUND
!| VARNAME        |-->| NAME OF THE VARIABLE Q
!| MESH           |-->| THE MESH
!| NPLAN          |-->| THE NUMBER OF VERTICAL LAYERS; THE DATA ARE COPIED TO ALL LAYERS
!| THEFILE        |-->| THE FILE OBJECT CONTAINING THE DATA
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_HERMES
      USE DECLARATIONS_TELEMAC2D, ONLY : TEL_OFFSET
      
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=16), INTENT(IN)      :: VARNAME
      DOUBLE PRECISION, INTENT(IN)       :: AT
      DOUBLE PRECISION, INTENT(INOUT)    :: Q(NPOIN)
      INTEGER         , INTENT(IN)       :: NPOIN,NPTFR, NUMLIQ(NPTFR)

      LOGICAL,DIMENSION(NPTFR), INTENT(INOUT)  ::  FOUND
      TYPE(BIEF_MESH), INTENT(IN)        :: MESH
      TYPE(BIEF_FILE), INTENT(INOUT)     :: THEFILE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES RELATIVE TO THE BINARY FILE
      INTEGER :: NPOINBND,NPLANBND,NVAR
      INTEGER :: I,J,KK,IERR,ITMP
      INTEGER :: IPOIN2,IPOB,IPTFR,N
      INTEGER :: NFIC, NDP

      CHARACTER(LEN=16), ALLOCATABLE :: BNAMES(:)
      CHARACTER(LEN=16), ALLOCATABLE :: BUNIT(:)
!
      INTEGER, ALLOCATABLE :: IKLE(:), IKLE_LOC(:)
      DOUBLE PRECISION, ALLOCATABLE :: VARVALUE(:)

      
      LOGICAL :: ISOBC

      LOGICAL, SAVE :: DEJA  = .FALSE.
      CHARACTER(LEN=8)       :: FFORMAT
!

!
!-----------------------------------------------------------------------
!
!     INITIALISE THE ARRAY TO BE FILLED

      NFIC   = THEFILE%LU
      FFORMAT= THEFILE%FMT
      !DATAFILES OF POINT TYPE ARE BEING READ
      NDP    = 1


      DO J=1,NPOIN
        Q(J) = 0.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
!     READ THE BINARY BOUNDARY DATA FILE
!     AND STORE VARIABLE VALUE AND Z VALUE
!
!-----------------------------------------------------------------------
!
!     GET THE NUMBER OF POINTS IN THE BOUNDARY FILE
!
! todo QUADRANGLE_ELT_TYPE
      CALL GET_MESH_NPOIN(FFORMAT,NFIC,POINT_ELT_TYPE,
     &                    NPOINBND,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D: GET_MESH_NPOIN")

!-----------------------------------------------------------------------
!
!     ALLOCATE TWO ARRAYS TO STORE THE VARIABLE VALUES AND THE
!     ELEVATION VALUES
!
      ALLOCATE(VARVALUE(NPOINBND),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ2D: VARVALUE")

!-----------------------------------------------------------------------
!
!     STORE THE VARIABLE VALUES IN VARVALUE
!
      CALL FIND_VARIABLE(FFORMAT,NFIC,VARNAME,VARVALUE,NPOINBND,IERR,
     &                   TIME=AT,EPS_TIME=1.D-6,
     &                   FILEOBJ=THEFILE,OFFSET=TEL_OFFSET)
      IF(IERR.EQ.HERMES_VAR_UNKNOWN_ERR) THEN
!        WRITE(LU,103) VARNAME
!103     FORMAT(1X,'WARNING:',/,
!     &    1X,'   READ_BIN_FRLIQ2D: THE VARIABLE ',A16,/,
!     &    1X,'   IS MISSING IN THE BINARY BOUNDARY DATA FILE.',/,
!     &    1X,'   ITS VALUE IS TAKEN IN THE ASCII FILE')
        FOUND = .FALSE.
        DEALLOCATE(VARVALUE)
        RETURN
      ELSE
        FOUND = .TRUE.
      ENDIF
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D: FIND_VARIABLE")

!
!-----------------------------------------------------------------------
!
!     GET THE IKLE VALUES IN THE BOUNDARY FILE
!     IN THE BOUNDARY FILE, IKLE IS THE GLOBAL NUMBER OF THE BOTTOM
!     POINT AT THE SAME 2D LOCATION ON EVERY LAYER
!
      ALLOCATE(IKLE(NPOINBND),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ2D: IKLE")

      CALL GET_MESH_CONNECTIVITY
     &(FFORMAT,NFIC,POINT_ELT_TYPE,IKLE,NPOINBND,NDP,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D:  GET_MESH_CONNECTIVITY")

      !CHECK THAT POINTS IN IKLE ARE INDEED ON THE BOUNDARY
      IF (.NOT.DEJA) THEN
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
                 CALL PLANTE(1)                    
             ENDIF
          ENDDO
          DEALLOCATE(IKLE_LOC)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     GET THE NUMBER OF PLANES IN THE BOUNDARY FILE
!
      CALL GET_MESH_NPLAN(FFORMAT,NFIC,NPLANBND,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D2D: GET_MESH_NPLAN")
      IF (NPLANBND.GT.1) THEN
          WRITE (LU,*) 
     &      'READ_BIN_FRILQ2D2D: MORE THAN ONE VERTICAL LAYER: ',
     &     NPLANBND,'. NOT ALLOWED! USE 3D METHOD INSTEAD'
          CALL PLANTE(1)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     GET THE NUMBER OF VARIABLES IN THE BOUNDARY FILE
!     THEN ALLOCATE TWO ARRAYS AND STORE THE VARIABLES
!     NAMES AND UNITS IN THEM
!
      CALL GET_DATA_NVAR(FFORMAT,NFIC,NVAR,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D: GET_DATA_NVAR")

      ALLOCATE(BNAMES(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ2D: BNAMES")
      ALLOCATE(BUNIT(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ2D: BUNIT")

      CALL GET_DATA_VAR_LIST(FFORMAT,NFIC,NVAR,BNAMES,BUNIT,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D: GET_DATA_VAR_LIST")

!-----------------------------------------------------------------------
!
!     IN CASE VARNAME IS THE ELEVATION, GET
!     THE VALUES OF ELEVATION AT THE FREE-SURFACE ONLY
!
!-----------------------------------------------------------------------
!
!     INTERPOLATE THE VARIABLE BETWEEN THE PLANES OF THE BOUNDARY FILE
!
      DO IPTFR=1,NPTFR
        FOUND(IPTFR) = .FALSE.
        IF(NUMLIQ(IPTFR).EQ.0) CYCLE
        IPOIN2 = MESH%NBOR%I(IPTFR)
        N=IPOIN2
        IF(NCSIZE.GT.1) N=MESH%KNOLG%I(IPOIN2) ! 2D NODE NUMBER
        ! FIND THE CORRESPONDING BOTTOM POINT IPOB
        ! THE BOUNDARY FILE: IT HAS THE FIRST MATCHING IKLE
        IPOB = 0
        DO KK = 1,NPOINBND
          IF(IKLE(KK).EQ.N) THEN
            IPOB = KK
            EXIT
          ENDIF
        ENDDO
        IF( IPOB.EQ.0 ) THEN
          IF (.NOT. DEJA) THEN
            WRITE(LU,107) N
          ENDIF
107       FORMAT(1X,'WARNING: READ_BIN_FRLIQ: NODE',I8,/,
     &    1X,'   MISSING IN',/,
     &    1X,'   THE BINARY BOUNDARY DATA FILE')

          CYCLE
        ELSE
          FOUND(IPTFR) = .TRUE.
        ENDIF
        Q(IPTFR) = VARVALUE(IPOB)
      ENDDO
      IF (.NOT.DEJA) THEN
           DEJA  =.TRUE.
      ENDIF

      DEALLOCATE(VARVALUE,STAT=IERR)
      DEALLOCATE(BNAMES)
      DEALLOCATE(BUNIT)
      DEALLOCATE(IKLE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
