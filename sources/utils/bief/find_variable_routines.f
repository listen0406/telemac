      MODULE FIND_VARIABLE_ROUTINES

      USE BIEF_DEF
!      USE BIEF, EX_FIND_VARIABLE => FIND_VARIABLE
      USE INTERFACE_HERMES
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

      CONTAINS

!----------------------------------------------------------------------
!                   ********************************
                    SUBROUTINE FIND_VARIABLE_PREPARE
!                   ********************************
!
     &(FILEOBJ,MESH,INIT_TMPIN)
!
!***********************************************************************
! HERMES   V7P2
!***********************************************************************
!
!brief    Prepares everything for find variable
!

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

!| FILEOBJ        |-->| THE FILE OBJECTED, USED TO STORE DATA TEMPORARILY
!| MESH           |-->| MESH AT WHICH THE DATA SHOULD BE INTERPOLATED
!| INIT_TMPIN     |-->| INITIALIZE TEMPORARY DATA OBJECTS

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE),  INTENT(INOUT)         :: FILEOBJ
      TYPE(BIEF_MESH),  INTENT(IN), OPTIONAL  :: MESH
      LOGICAL,          INTENT(IN), OPTIONAL  :: INIT_TMPIN

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: IERR, I
      INTEGER, PARAMETER :: MAXBLOCK = 256
      LOGICAL :: INIT_TMP

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      IF (PRESENT(INIT_TMPIN)) THEN
        INIT_TMP = INIT_TMPIN
      ELSE
        INIT_TMP = .TRUE.
      ENDIF

      !ALLOCATE INTERPOLATION DATA ON FIRST CALL

      FILEOBJ%IS_INITIALIZED = .TRUE.
      IF (INIT_TMP) THEN
        ALLOCATE(FILEOBJ%REC_OLD(MAXFILEVAR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'REC_OLD')
        FILEOBJ%REC_OLD = -1
        ALLOCATE(FILEOBJ%REC_NEW(MAXFILEVAR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'REC_NEW')
        FILEOBJ%REC_NEW = -1
        ALLOCATE(FILEOBJ%TIME_OLD(MAXFILEVAR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'TIME_OLD')
        FILEOBJ%TIME_OLD = -HUGE(1.0D0)
        ALLOCATE(FILEOBJ%TIME_NEW(MAXFILEVAR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'TIME_NEW')
        FILEOBJ%TIME_NEW = -HUGE(1.0D0)
      ENDIF  
      ALLOCATE(FILEOBJ%VARNAME(MAXFILEVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VARNAME')
      DO I=1,MAXFILEVAR
        FILEOBJ%VARNAME(I) = '                '
      ENDDO
      IF (INIT_TMP) THEN
        FILEOBJ%DATA_OLD%MAXBLOCK = MAXBLOCK
        IF(.NOT.ASSOCIATED(FILEOBJ%DATA_OLD%ADR)) THEN
          ALLOCATE(FILEOBJ%DATA_OLD%ADR(MAXBLOCK),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'DATA_OLD')
          DO I=1,MAXBLOCK
            NULLIFY(FILEOBJ%DATA_OLD%ADR(I)%P)
          ENDDO
        ENDIF
        FILEOBJ%DATA_NEW%MAXBLOCK = MAXBLOCK
        IF(.NOT.ASSOCIATED(FILEOBJ%DATA_NEW%ADR)) THEN
          ALLOCATE(FILEOBJ%DATA_NEW%ADR(MAXBLOCK),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'DATA_NEW')
          DO I=1,MAXBLOCK
            NULLIFY(FILEOBJ%DATA_NEW%ADR(I)%P)
          ENDDO
        ENDIF
      ENDIF

      IF (PRESENT(MESH)) THEN
        CALL FIND_VARIABLE_INTERPW(FILEOBJ,MESH)
      ELSE
        FILEOBJ%INTERP = .FALSE.
      ENDIF

      RETURN

      END SUBROUTINE

!----------------------------------------------------------------------

!                   ********************************
                    SUBROUTINE FIND_VARIABLE_INTERPW
!                   ********************************
!
     &(FILEOBJ,MESH)
!
!***********************************************************************
! HERMES   V7P2
!***********************************************************************
!
!brief    Determines weight factors for spatial interpolation
!         Tese are for each point on mesh (with size mesh%npoin)
!         interpolated from fileobj (on a different mesh fileobj%mesh)
!+


!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FILEOBJ        |-->| THE FILE OBJECTED, USED TO STORE DATA TEMPORARILY
!| MESH           |-->| MESH AT WHICH THE DATA SHOULD BE INTERPOLATED

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERPTRI, ONLY :  INTERP_POINT_PREPARE, INTERPDATA
      USE INTERFACE_PARALLEL, ONLY : P_MAX
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

      TYPE (BIEF_FILE),  INTENT(INOUT)  :: FILEOBJ
      TYPE (BIEF_MESH),  INTENT(IN)     :: MESH

      CHARACTER(LEN=8)   :: FFORMAT
      INTEGER  :: FID, I, J,JMIN, NPLAN, IERR, TYP_ELEM, NELEM, NPOIN,
     &  NDP

      INTEGER, ALLOCATABLE  :: TMPIKLE(:)
      LOGICAL, ALLOCATABLE, TARGET  :: MASKARR(:)
      DOUBLE PRECISION :: MAXDIST,TMPDIST,MINDIST
      DOUBLE PRECISION, PARAMETER  :: EPS = 1.0D-6

      TYPE (INTERPDATA) :: INVAR   !todo save needed
      TYPE (BIEF_MESH)  :: TMPMESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+


      !Set constants
      NPOIN   = MESH%NPOIN
      FFORMAT = FILEOBJ%FMT
      FID     = FILEOBJ%LU
      !See whether to use a different mesh
      TYP_ELEM = TRIANGLE_ELT_TYPE
      CALL GET_MESH_NPOIN_PER_ELEMENT(FFORMAT,FID,
     &     TYP_ELEM,NDP,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE:GET_MESH_NPOIN_PER_ELEM")
      CALL GET_MESH_NPOIN(FFORMAT,FID,TYP_ELEM,
     &                  FILEOBJ%NPOIN,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE: GET_MESH_NPOIN")
        IF (NDP.NE.3) THEN
          WRITE (LU,*) FILEOBJ%TELNAME,
     &       ': MUST BE TRIANGULAR, WITH 3 POINTS. NDP IS NOW',NDP
          CALL PLANTE(1)
        ENDIF

      !Allocate data
      FILEOBJ%INTERP = .TRUE.

      ALLOCATE(TMPMESH%NPOIN,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::NPOIN')
      ALLOCATE(TMPMESH%NELEM,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::NELEM')

      TMPMESH%NPOIN = FILEOBJ%NPOIN

      !CHECK THAT THE MESH IS 2D
      CALL GET_MESH_NPLAN(FFORMAT,FID,NPLAN,IERR)
      CALL CHECK_CALL(IERR,"FIND_VARIABLE: GET_MESH_NPLAN")
      IF (NPLAN.GT.1) THEN
        WRITE (LU,*)
     &      'DIFFERENT MESH IN FIND VARIABLE ONLY FOR 2D MESH'
        CALL PLANTE(1)
      ENDIF

      !get number of data
      CALL GET_MESH_NELEM(FFORMAT,FID,TYP_ELEM,
     &      NELEM,IERR)
      TMPMESH%NELEM = NELEM
      CALL CHECK_CALL(IERR,"FIND_VARIABLE: GET_MESH_NELEM")

      ! Read x and y coordinates in the new mesh
      !First allocate data for mesh
      ALLOCATE(TMPMESH%X,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::X')
      NULLIFY(TMPMESH%X%R)
      ALLOCATE(TMPMESH%Y,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::Y')
      NULLIFY(TMPMESH%Y%R)
      ALLOCATE(TMPMESH%IKLE,STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::IKLE')
      NULLIFY(TMPMESH%IKLE%I)

      !note, we cannot use bief_allvec here, because then we need the mesh, which we do not have yes
      ALLOCATE(TMPMESH%X%R(TMPMESH%NPOIN),
     &     STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::TMPMESH%X')
      ALLOCATE(TMPMESH%Y%R(TMPMESH%NPOIN),
     &     STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::TMPMESH%Y')
      ALLOCATE(TMPMESH%IKLE%I(NELEM*NDP),
     &     STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::TMPMESH%IKLE')

      !Read x, y and ikle
      CALL GET_MESH_COORD(FFORMAT,FID,1,2,
     &      TMPMESH%NPOIN,TMPMESH%X%R,IERR)
      CALL CHECK_CALL(IERR,
     &      "FIND_VARIABLE:GET_MESH_COORD:X")
      CALL GET_MESH_COORD(FFORMAT,FID,2,2,
     &      TMPMESH%NPOIN,TMPMESH%Y%R,IERR)
      CALL CHECK_CALL(IERR,
     &      "FIND_VARIABLE:GET_MESH_COORD:Y")

      !check whether interpolation is needed
      IF (TMPMESH%NPOIN.EQ.MESH%NPOIN) THEN
        ! get the distance between all nodes
        MAXDIST = 0.0D0
        DO I = 1,MESH%NPOIN
          TMPDIST = (TMPMESH%X%R(I)-MESH%X%R(I))**2 +
     &              (TMPMESH%Y%R(I)-MESH%Y%R(I))**2
          MAXDIST = MAX(MAXDIST,TMPDIST)
        ENDDO
      ELSE
        MAXDIST = HUGE(0.0D0)
      ENDIF
      IF (NCSIZE.GT.1) MAXDIST = P_MAX(MAXDIST)

      !no interpolaton needed
      IF (MAXDIST.LT.EPS) THEN
        FILEOBJ%INTERP = .FALSE.
        !clean memory
        DEALLOCATE(TMPMESH%NPOIN,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NPOIN')
        DEALLOCATE(TMPMESH%NELEM,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NELEM')
        DEALLOCATE(TMPMESH%X%R,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:X')
        DEALLOCATE(TMPMESH%Y%R,STAT=IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:Y')

        RETURN
      ENDIF

      !Allocate weights for interrpolation
      ALLOCATE(FILEOBJ%WTS(NPOIN,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::WTS')
      FILEOBJ%WTS = 0.0D0
      ALLOCATE(FILEOBJ%INDEX(NPOIN,3),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::INDEX')
      FILEOBJ%INDEX = 0
      ALLOCATE(MASKARR(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::MASKARR')

      ALLOCATE(FILEOBJ%TMP(FILEOBJ%NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::FILEOBJ%TMP')

      INVAR%WEIGHTS=>FILEOBJ%WTS
      INVAR%POINTLIST=>FILEOBJ%INDEX
      INVAR%MASKARR=>MASKARR

      !Allocate and read ikle
      ALLOCATE(TMPIKLE(NELEM*NDP),
     &     STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'FIND_VARIABLE::TMPIKLE')

      CALL GET_MESH_CONNECTIVITY(FFORMAT,FID,TYP_ELEM,
     &    TMPIKLE,NELEM,NDP,IERR)
      CALL CHECK_CALL(IERR,
     &      "FIND_VARIABLE:GET_MESH_CONNECTIVITY")

      DO I=1,NELEM
        TMPMESH%IKLE%I(I)         = TMPIKLE(3*(I-1)+1)
        TMPMESH%IKLE%I(I+NELEM)   = TMPIKLE(3*(I-1)+2)
        TMPMESH%IKLE%I(I+2*NELEM) = TMPIKLE(3*(I-1)+3)
      ENDDO
      DEALLOCATE(TMPIKLE)

      !MAKE WEIGHTS FOR LINEAR INTERPOLATION
      CALL INTERP_POINT_PREPARE(MESH%X%R,
     &      MESH%Y%R,NPOIN,INVAR, 1, TMPMESH)

      !USE NEAREST NEIGHBOUR FOR POINTS THAT WERE NOT FOUND
      IF (ANY(INVAR%POINTLIST.EQ.0)) THEN
        DO I=1,MESH%NPOIN
          IF(INVAR%POINTLIST(I,1).EQ.0) THEN
            MINDIST = HUGE(0.0D0)
            !NOTE FILEOBJ IS NOT IN PARALLEL
            DO J=1,TMPMESH%NPOIN
              TMPDIST =
     &             (MESH%X%R(I)-TMPMESH%X%R(J))**2 +
     &             (MESH%Y%R(I)-TMPMESH%Y%R(J))**2
              IF (TMPDIST.LT.MINDIST) THEN
                MINDIST = TMPDIST
                JMIN = J
              ENDIF
            ENDDO
            INVAR%POINTLIST(I,:) = JMIN
            INVAR%WEIGHTS(I,:) =(/1.0D0,0.0D0,0.0D0/)
          ENDIF
        ENDDO
      ENDIF

      DEALLOCATE(MASKARR,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:MASKARR')
      DEALLOCATE(TMPMESH%NPOIN,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NPOIN')
      DEALLOCATE(TMPMESH%NELEM,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:NELEM')
      DEALLOCATE(TMPMESH%X%R,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:X')
      DEALLOCATE(TMPMESH%Y%R,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:Y')
      DEALLOCATE(TMPMESH%IKLE%I,STAT=IERR)
      CALL CHECK_CALL(IERR,'FIND_VARIABLE_INTERPW:DEALLOCATE:IKLE')

      RETURN

      END SUBROUTINE


!----------------------------------------------------------------------


!                   ************************
                    SUBROUTINE FIND_VARIABLE_OBJ_PREPARE
!                   ************************
!
     &(FILEOBJ,NPOIN,VAR_NAME,FILEIND)
!
!***********************************************************************
! HERMES   V7P2
!***********************************************************************
!
!brief    Cleans the memory

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| EPS_TIME       |-->| EPSILON TO DETERMINE IF TWO TIMES ARE EQUAL

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

      TYPE (BIEF_FILE),  INTENT(INOUT)  :: FILEOBJ
      INTEGER,  INTENT(IN)              :: NPOIN
      INTEGER,  INTENT(OUT)             :: FILEIND
      CHARACTER(LEN=16), INTENT(IN)     :: VAR_NAME

!----------------------------------------------------------------------

      INTEGER :: I, IERR

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+


      !find the variable in the file object
      FILEIND = 0
      DO I=1,FILEOBJ%NRVAR
        IF (FILEOBJ%VARNAME(I).EQ.VAR_NAME) THEN
          FILEIND=I
          EXIT
        ENDIF
      ENDDO

      ! VARIABLE NOT YET FOUND. ADD TO THE LIST
      IF (FILEIND.EQ.0) THEN
        FILEOBJ%NRVAR  = FILEOBJ%NRVAR + 1
        FILEIND        = FILEOBJ%NRVAR
        IF (FILEIND.GT.MAXFILEVAR) THEN
          WRITE (LU,*) 'TOO MANY VARIABLES IN ',FILEOBJ%TELNAME
          CALL PLANTE(1)
        ENDIF
        FILEOBJ%VARNAME(FILEIND) = VAR_NAME
        !ALLOCATE DATA IN STRUCUTRE. NOT SURE HOW TO DO IT USING BIEF_ALLVEC. THIS IS WAY EASIER IN THIS CASE.
        !NO PROBLEM AS LONG AS VARIABLE IS USED AS  DONE IN HERE
        ALLOCATE(FILEOBJ%DATA_OLD%ADR(FILEIND)%P,STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_OLD_P')
        ALLOCATE(FILEOBJ%DATA_OLD%ADR(FILEIND)%P%R(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_OLD_R')
        ALLOCATE(FILEOBJ%DATA_NEW%ADR(FILEIND)%P,STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_NEW_P')
        ALLOCATE(FILEOBJ%DATA_NEW%ADR(FILEIND)%P%R(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,VAR_NAME//'DATA_NEW_R')
      ENDIF

      RETURN

      END SUBROUTINE


!----------------------------------------------------------------------

!                   *********************************
                    SUBROUTINE FIND_VARIABLE_GET_DATA
!                   *********************************
!
     &(FILEOBJ,VAR_NAME,RECORD,RES,NPOIN,IERR_OUT)
!
!***********************************************************************
! HERMES   V7P2
!***********************************************************************
!
!brief    Cleans the memory

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| EPS_TIME       |-->| EPSILON TO DETERMINE IF TWO TIMES ARE EQUAL

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

      TYPE (BIEF_FILE),  INTENT(INOUT)  :: FILEOBJ
      INTEGER,  INTENT(IN)              :: NPOIN,RECORD
      CHARACTER(LEN=16), INTENT(IN)     :: VAR_NAME
      DOUBLE PRECISION,  INTENT(INOUT)  :: RES(NPOIN)
      INTEGER, OPTIONAL,  INTENT(OUT)    :: IERR_OUT

!--------------------------------------------------------------

      INTEGER          :: I, IERR, FID, I1,I2,I3
      DOUBLE PRECISION :: W1,W2,W3
      CHARACTER(LEN=8) :: FFORMAT

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+


      FFORMAT = FILEOBJ%FMT
      FID     = FILEOBJ%LU

      IF (FILEOBJ%INTERP) THEN
        !read data on temporary mesh
        CALL GET_DATA_VALUE(FFORMAT,FID,RECORD,
     &      VAR_NAME,FILEOBJ%TMP,FILEOBJ%NPOIN,IERR)
        CALL CHECK_CALL(IERR,'FIND_VARIABLE_GET_DATA:TMP')
              !spatial interpolation
        DO I=1,NPOIN
          I1 = FILEOBJ%INDEX(I,1)
          I2 = FILEOBJ%INDEX(I,2)
          I3 = FILEOBJ%INDEX(I,3)
          W1 = FILEOBJ%WTS(I,1)
          W2 = FILEOBJ%WTS(I,2)
          W3 = FILEOBJ%WTS(I,3)
          RES(I) = W1*FILEOBJ%TMP(I1) +
     &             W2*FILEOBJ%TMP(I2) +
     &             W3*FILEOBJ%TMP(I3)
        ENDDO
      ELSE
       !No spatial interpolation
        CALL GET_DATA_VALUE(FFORMAT,FID,RECORD,
     &    VAR_NAME,RES,NPOIN,IERR)
          CALL CHECK_CALL(IERR,
     &     'FIND_VARIABLE_GET_DATA:REC')
      ENDIF
      !prepare output
      IF (PRESENT(IERR_OUT)) THEN
        IERR_OUT=IERR
      ENDIF

      RETURN



      END SUBROUTINE

!----------------------------------------------------------------------





!----------------------------------------------------------------------

!                   ************************
                    SUBROUTINE FIND_VARIABLE_CLEAN
!                   ************************
!
     &(FILEOBJ,MAXVAR)
!
!***********************************************************************
! HERMES   V7P2
!***********************************************************************
!
!brief    Cleans the memory

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| EPS_TIME       |-->| EPSILON TO DETERMINE IF TWO TIMES ARE EQUAL

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

      TYPE (BIEF_FILE),  INTENT(INOUT)  :: FILEOBJ(MAXVAR)
      INTEGER,  INTENT(IN)              :: MAXVAR

      INTEGER :: I, IERR, IVAR

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      DO I=1,MAXVAR
        IF (FILEOBJ(I)%IS_INITIALIZED) THEN
          DEALLOCATE(FILEOBJ(I)%REC_OLD,STAT=IERR)
          CALL CHECK_CALL(IERR,'REC_OLD')
          DEALLOCATE(FILEOBJ(I)%REC_NEW,STAT=IERR)
          CALL CHECK_CALL(IERR,'REC_NEW')
          DEALLOCATE(FILEOBJ(I)%TIME_OLD,STAT=IERR)
          CALL CHECK_CALL(IERR,'TIME_OLD')
          DEALLOCATE(FILEOBJ(I)%TIME_NEW,STAT=IERR)
          CALL CHECK_CALL(IERR,'TIME_NEW')
          DEALLOCATE(FILEOBJ(I)%VARNAME,STAT=IERR)
          FILEOBJ(I)%IS_INITIALIZED = .FALSE.
          DO IVAR = 1,FILEOBJ(I)%NRVAR
            DEALLOCATE(FILEOBJ(I)%DATA_OLD%ADR(IVAR)%P%R,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_OLD')
            DEALLOCATE(FILEOBJ(I)%DATA_NEW%ADR(IVAR)%P%R,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_NEW')
            DEALLOCATE(FILEOBJ(I)%DATA_OLD%ADR(IVAR)%P,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_OLD')
            DEALLOCATE(FILEOBJ(I)%DATA_NEW%ADR(IVAR)%P,STAT=IERR)
            CALL CHECK_CALL(IERR,'DATA_NEW')
          ENDDO
          FILEOBJ(I)%NRVAR = 0

          IF(FILEOBJ(I)%INTERP) THEN
            DEALLOCATE(FILEOBJ(I)%WTS,STAT=IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE::WTS')
            DEALLOCATE(FILEOBJ(I)%INDEX,STAT=IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE::INDEX')
            DEALLOCATE(FILEOBJ(I)%TMP,STAT=IERR)
            CALL CHECK_CALL(IERR,'FIND_VARIABLE::FILEOBJ%TMP')
          ENDIF
          FILEOBJ(I)%INTERP = .FALSE.
        ENDIF
      ENDDO

      RETURN



      END SUBROUTINE

!----------------------------------------------------------------------

      END MODULE