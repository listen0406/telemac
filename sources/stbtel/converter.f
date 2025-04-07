!                 ****************
                  MODULE CONVERTER
!                 ****************
!
!***********************************************************************
! STBTEL
!***********************************************************************
!
!brief    Contains functions used to convert mesh files from one format
!+        to another
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_HERMES
      USE DECLARATIONS_STBTEL, ONLY: INFILE,INFMT,BOUNDFILE,
     &                               OUTFILE,OUTFMT,OUTBNDFILE,DEBUG,
     &                               AUTO_PRECISION
      USE DECLARATIONS_SPECIAL
      USE MOD_MERGE_SORT, ONLY: MERGE_SORT
!
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      CONTAINS
!
      SUBROUTINE CONVERT(LOC_INPFILE,LOC_BNDFILE,
     &                   LOC_OUTFILE,LOC_OUTBNDFILE)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!brief   Convert an input mesh file from one format to another, guessing
!+       the format from the file name extension. The names of the input
!+       and output boundary condition files can be empty, in which case
!+       only the mesh file is converted.
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LOC_INPFILE        |-->| Name of the input file
!| LOC_BNDFILE        |-->| Name of the input boundary file
!| LOC_INPFILE        |-->| Name of the output file
!| LOC_BNDFILE        |-->| Name of the boundary file
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     NAME IN THE TEMPORARY FOLDER OF THE FILES :
!      EQUAL ' ' IF FILE NOT AVAILABLE
      CHARACTER(LEN=MAXLENFILE), INTENT(IN) :: LOC_INPFILE
      CHARACTER(LEN=MAXLENFILE), INTENT(IN) :: LOC_BNDFILE
      CHARACTER(LEN=MAXLENFILE), INTENT(IN) :: LOC_OUTFILE
      CHARACTER(LEN=MAXLENFILE), INTENT(IN) :: LOC_OUTBNDFILE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I,J
      INTEGER :: IERR
      CHARACTER(LEN=80) :: TITLE
      INTEGER :: INFID, OUTFID
      INTEGER :: DATE(6)
      INTEGER :: DATE2(3),TIME2(3)
      INTEGER :: TYP_ELEM, TYP_BND_ELEM
      INTEGER :: NPOIN,NELEM,NDP
      INTEGER :: NPLAN, NPTIR
      INTEGER :: NDIM
      DOUBLE PRECISION, ALLOCATABLE :: X(:),Y(:),Z(:)
      INTEGER :: NELEBD, NPTFR, NDP_BND
      INTEGER, ALLOCATABLE :: IKLE(:)
      INTEGER, ALLOCATABLE :: IKLES(:)
      INTEGER, ALLOCATABLE :: IKLE_BND(:)
      INTEGER, ALLOCATABLE :: IKLES_BND(:)
      INTEGER, ALLOCATABLE :: KNOLG(:)
      INTEGER, ALLOCATABLE :: IPOBO(:)
      INTEGER, ALLOCATABLE :: LIHBOR(:)
      INTEGER, ALLOCATABLE :: LIUBOR(:)
      INTEGER, ALLOCATABLE :: LIVBOR(:)
      INTEGER, ALLOCATABLE :: LITBOR(:)
      INTEGER, ALLOCATABLE :: COLOR(:)
      DOUBLE PRECISION, ALLOCATABLE :: UBOR(:),VBOR(:)
      DOUBLE PRECISION, ALLOCATABLE :: HBOR(:),CHBORD(:)
      DOUBLE PRECISION, ALLOCATABLE :: TBOR(:),ATBOR(:)
      DOUBLE PRECISION, ALLOCATABLE :: BTBOR(:)
      INTEGER, ALLOCATABLE :: NBOR(:)
      INTEGER :: NTIMESTEP
      INTEGER :: NVAR
      DOUBLE PRECISION :: TIME
      CHARACTER(LEN=16), ALLOCATABLE :: VAR_NAME(:)
      CHARACTER(LEN=16), ALLOCATABLE :: VAR_UNIT(:)
      CHARACTER(LEN=32), ALLOCATABLE :: VAR_NAMES(:)
      CHARACTER(LEN=32) :: VARNAME
      DOUBLE PRECISION, ALLOCATABLE :: VAR_VALUE(:)
      INTEGER :: ITIME, IVAR
      INTEGER :: X_ORIG, Y_ORIG
      LOGICAL :: ISDOUBLE
!=======================================================================
!     READING MESH FILE AND FILLING MESH_OBJ
!=======================================================================
!
      IF(DEBUG) WRITE(LU,*) '---FILES INFORMATION---'
      IF(DEBUG) WRITE(LU,*) 'INPUT FILE        : ',INFILE
      IF(DEBUG) WRITE(LU,*) 'INPUT FORMAT      : ',INFMT
      IF(DEBUG) WRITE(LU,*) 'BOUNDARY FILE     : ',BOUNDFILE
      IF(DEBUG) WRITE(LU,*) 'OUTPUT FILE       : ',OUTFILE
      IF(DEBUG) WRITE(LU,*) 'OUTPUT FORMAT     : ',OUTFMT
      IF(DEBUG) WRITE(LU,*) 'OUT BOUNDARY FILE : ',OUTBNDFILE
!
!-----------------------------------------------------------------------
!

      CALL OPEN_MESH(INFMT,LOC_INPFILE,INFID,'READ     ',IERR)
      CALL CHECK_CALL(IERR,'CONVERT:OPEN_MESH:IN')

      CALL GET_MESH_TITLE(INFMT,INFID,TITLE,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_TITLE')
      CALL GET_MESH_DATE(INFMT,INFID,DATE,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_DATE')

      CALL GET_MESH_DIMENSION(INFMT,INFID,NDIM,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_DIMENSION')

      ! IDENTIFYING ELEMENTS TYPE
      IF(NDIM.EQ.2) THEN
        TYP_ELEM = TRIANGLE_ELT_TYPE
      ELSE
        TYP_ELEM = PRISM_ELT_TYPE
      ENDIF
      IF(INFMT(1:3).EQ.'MED') THEN
        TYP_BND_ELEM = EDGE_BND_ELT_TYPE
        NDP_BND = 2
        ! CHECKING IF WE HAVE ANY EDGES
        CALL GET_MESH_NELEM(INFMT,INFID,TYP_BND_ELEM,NELEM,IERR)
        IF(IERR.NE.0.OR.NELEM.EQ.0) THEN
          TYP_BND_ELEM = POINT_BND_ELT_TYPE
          NDP_BND = 1
        ENDIF
      ELSE
        TYP_BND_ELEM = POINT_BND_ELT_TYPE
        NDP_BND = 1
      ENDIF

      CALL GET_MESH_NPOIN(INFMT,INFID,TYP_ELEM,NPOIN,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_NPOIN')
      CALL GET_MESH_NELEM(INFMT,INFID,TYP_ELEM,NELEM,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_NELEM')
      CALL GET_MESH_NPOIN_PER_ELEMENT(INFMT,INFID,TYP_ELEM,NDP,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_NDP')
      CALL GET_MESH_NPLAN(INFMT,INFID,NPLAN,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_NPLAN')
      CALL GET_MESH_ORIG(INFMT,INFID,X_ORIG,Y_ORIG,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_ORIG')

      ALLOCATE(X(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'X')
      ALLOCATE(Y(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'Y')
      CALL GET_MESH_COORD(INFMT,INFID,1,NDIM,NPOIN,X,IERR)
      CALL GET_MESH_COORD(INFMT,INFID,2,NDIM,NPOIN,Y,IERR)
      IF(NDIM.EQ.3) THEN
        ALLOCATE(Z(NPOIN),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'Z')
        ! IN SERAFIN FORMAT Z COORD ARE IN A VARIABLE OF THE FILE
        ! EITHER "COTE Z" OR "ELEVATION Z"
        ! WE TAKE THE VALUE OF THE VARIABLE AT TIME 0 FOR Z COORDINATES
        ! IF THEY ARE NOT IN THE FILE THE COORDINATES ARE SET TO ZERO
        IF(INFMT(1:7).EQ.'SERAFIN') THEN
          VARNAME = ' '
          VARNAME = 'ELEVATION Z'
          CALL GET_DATA_VALUE(INFMT,INFID,0,VARNAME,
     &                        Z,NPOIN,IERR)
          IF(IERR.NE.0) THEN
            VARNAME = ' '
            VARNAME = 'COTE Z'
            CALL GET_DATA_VALUE(INFMT,INFID,0,VARNAME,
     &                          Z,NPOIN,IERR)
            IF(IERR.NE.0) THEN
              WRITE(LU,*) "COULD NOT READ Z COORDINATES FROM FILE"//
     &            " NEITHER 'COTE Z' NOR 'ELEVATION Z' ARE IN THE FILE"
              Z = 0.D0
            ENDIF
          ENDIF

        ELSE
          CALL GET_MESH_COORD(INFMT,INFID,3,NDIM,NPOIN,Z,IERR)
        ENDIF
      ENDIF

      ALLOCATE(IKLE(NELEM*NDP),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'IKLE')
      CALL GET_MESH_CONNECTIVITY(INFMT,INFID,TYP_ELEM,
     &                           IKLE,NELEM,NDP,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_CONNECTIVITY')

      CALL GET_MESH_NPTIR(INFMT,INFID,NPTIR,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_NPTIR')

      IF (OUTFMT(1:8).EQ."SERAFIN ".AND.AUTO_PRECISION) THEN
        CALL CHECK_COORD_PRECISION(X,Y,IKLE,NELEM,NDP,NPOIN,ISDOUBLE)
        IF (OUTFMT(1:7).EQ."SERAFIN".AND.ISDOUBLE) THEN
          WRITE(LU,*) "THE OUTPUT FORMAT IS NOT ADEQUATE WITH THE"//
     &                " PRECISION OF THE COORDINATES THE FILE WILL"//
     &                " INSTEAD BE WRITTEN IN SERAFIND"
          OUTFMT = "SERAFIND"
        ENDIF
      ENDIF

      ALLOCATE(KNOLG(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'KNOLG')
      IF(NPTIR.GT.0) THEN
        CALL GET_MESH_L2G_NUMBERING(INFMT,INFID,KNOLG,NPOIN,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_MESH_L2G_NUMBERING')
      ELSE
        KNOLG = 0
      ENDIF

      ALLOCATE(IPOBO(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'IPOBO')
      IPOBO = 0

      IF(BOUNDFILE(1:1).NE.' ') THEN
        CALL OPEN_BND(INFMT,LOC_BNDFILE,INFID,'READ     ',IERR)
        CALL CHECK_CALL(IERR,'CONVERT:OPEN_BND:IN')

        CALL GET_BND_NPOIN(INFMT,INFID,TYP_BND_ELEM,NPTFR,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_NPOIN')
        CALL GET_BND_NELEM(INFMT,INFID,TYP_BND_ELEM,NELEBD,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_NPOIN')

        CALL GET_BND_IPOBO(INFMT,INFID,NPOIN,NELEBD,TYP_BND_ELEM,
     &                     IPOBO,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_IPOBO')

        ALLOCATE(NBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'NBOR')
        CALL GET_BND_NUMBERING(INFMT,INFID,TYP_BND_ELEM,NPTFR,NBOR,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_NUMBERING')

        ALLOCATE(IKLE_BND(NELEBD*NDP_BND),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'IKLE_BND')
        CALL GET_BND_CONNECTIVITY(INFMT,INFID,TYP_BND_ELEM,
     &                            NELEBD,NDP_BND,IKLE_BND,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_CONNECTIVITY')

        ALLOCATE(LIHBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'LIHBOR')
        ALLOCATE(LIUBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'LIUBOR')
        ALLOCATE(LIVBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'LIVBOR')
        ALLOCATE(LITBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'LITBOR')
        ALLOCATE(HBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'HBOR')
        ALLOCATE(UBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'UBOR')
        ALLOCATE(VBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'VBOR')
        ALLOCATE(TBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'TBOR')
        ALLOCATE(ATBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'ATBOR')
        ALLOCATE(BTBOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'BTBOR')
        ALLOCATE(CHBORD(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'CHBORD')
        ALLOCATE(COLOR(NPTFR),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'COLOT')

        CALL GET_BND_VALUE(INFMT,INFID,TYP_BND_ELEM,NELEBD,
     &                     LIHBOR,LIUBOR, LIVBOR,HBOR,UBOR,VBOR,
     &                     CHBORD,.TRUE., LITBOR,TBOR,ATBOR,BTBOR,
     &                     NPTFR,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_VALUE')

        CALL GET_BND_COLOR(INFMT,INFID,TYP_BND_ELEM,NELEBD,COLOR,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_BND_COLOR')

        CALL CLOSE_BND(INFMT,INFID,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:CLOSE_BND:IN')
      ELSE
        NPTFR = 0
        NELEBD = 0
        IPOBO = 0
      ENDIF

      CALL GET_DATA_NTIMESTEP(INFMT,INFID,NTIMESTEP,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_DATA_NTIMESTEP')

      CALL GET_DATA_NVAR(INFMT,INFID,NVAR,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_DATA_NVAR')

      ALLOCATE(VAR_NAME(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VAR_NAME')
      ALLOCATE(VAR_UNIT(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VAR_UNIT')
      ALLOCATE(VAR_NAMES(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VAR_NAME')

      CALL GET_DATA_VAR_LIST(INFMT,INFID,NVAR,VAR_NAME,VAR_UNIT,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:GET_DATA_VAR_LIST')
      DO I=1,NVAR
        VAR_NAMES(I)(1:16) =  VAR_NAME(I)
        VAR_NAMES(I)(17:32) = VAR_UNIT(I)
      ENDDO

      CALL OPEN_MESH(OUTFMT,LOC_OUTFILE,OUTFID,'WRITE    ',IERR)
      CALL CHECK_CALL(IERR,'CONVERT:OPEN_MESH:OUT')

      IF(BOUNDFILE(1:1).NE.' ') THEN
        CALL OPEN_BND(OUTFMT,LOC_OUTBNDFILE,OUTFID,'WRITE    ',IERR)
        CALL CHECK_CALL(IERR,'CONVERT:OPEN_BND:OUT')
      ENDIF

      CALL SET_HEADER(OUTFMT,OUTFID,TITLE,NVAR,VAR_NAMES,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:SET_HEADER')
      DEALLOCATE(VAR_NAMES)

      DATE2 = DATE(1:3)
      TIME2 = DATE(4:6)
      ALLOCATE(IKLES(NELEM*NDP),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'IKLES')
      DO I=1,NELEM
        DO J=1,NDP
          IKLES(I+(J-1)*NELEM) = IKLE((I-1)*NDP+J)
        ENDDO
      ENDDO

      IF(NDIM.EQ.2) THEN
        CALL SET_MESH(OUTFMT,OUTFID,NDIM,TYP_ELEM,NDP,NPTFR,NPTIR,
     &                NELEM,NPOIN,IKLES,IPOBO,KNOLG,X,Y,NPLAN,
     &                DATE2,TIME2,X_ORIG,Y_ORIG,IERR)
      ELSE
        CALL SET_MESH(OUTFMT,OUTFID,NDIM,TYP_ELEM,NDP,NPTFR,NPTIR,
     &                NELEM,NPOIN,IKLES,IPOBO,KNOLG,X,Y,NPLAN,
     &                DATE2,TIME2,X_ORIG,Y_ORIG,IERR,Z)
      ENDIF
      CALL CHECK_CALL(IERR,'CONVERT:SET_MESH')

      IF(BOUNDFILE(1:1).NE.' ') THEN
        IF (OUTFMT(1:7).EQ.'SERAFIN') THEN
          ! SELAFIN expect point-based boundary elements
          TYP_BND_ELEM = POINT_BND_ELT_TYPE
          NDP_BND = 1
          ALLOCATE(IKLES_BND(NPTFR),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'IKLE_BND')
          IKLES_BND = NBOR
        ELSEIF (OUTFMT(1:3).EQ.'MED'
     &         .AND.TYP_BND_ELEM.EQ.POINT_BND_ELT_TYPE) THEN
          ! MED expect edge-based boundary elements
          TYP_BND_ELEM = EDGE_BND_ELT_TYPE
          NDP_BND = 2

          ! Get the edge-based boundary connectivity table
          DEALLOCATE(IKLE_BND)
          ALLOCATE(IKLE_BND(NELEBD*NDP_BND),STAT=IERR)
          CALL EXTRACT_BND_EDGES(IKLE, NELEM*NDP, IKLE_BND, NELEBD,
     &                           IERR)
          CALL CHECK_CALL(IERR,'CONVERT:EXTRACT_BND_EDGES')

          ! Reorder boundary connectivity to comply with MED indexation
          ALLOCATE(IKLES_BND(NELEBD*NDP_BND),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'IKLES_BND')
          DO I=1,NELEBD
            DO J=1,NDP_BND
              IKLES_BND(I+(J-1)*NELEBD) = IKLE_BND((I-1)*NDP_BND+J)
            ENDDO
          ENDDO

          ! Update the boundary types arrays
          CALL POINT2SEG_BND_TYPES(IKLE_BND,NELEBD,NBOR,LIHBOR,LIUBOR,
     &                             LIVBOR,LITBOR,IERR)
          CALL CHECK_CALL(IERR,'CONVERT:POINT2SEG_BND_TYPES')
        ELSE
          ALLOCATE(IKLES_BND(NPTFR),STAT=IERR)
          CALL CHECK_ALLOCATE(IERR,'IKLE_BND')
          IKLES_BND = IKLE_BND
        ENDIF
        CALL SET_BND(OUTFMT,OUTFID,TYP_BND_ELEM,NELEBD,NDP_BND,
     &               IKLES_BND,LIHBOR,LIUBOR,LIVBOR,HBOR,UBOR,VBOR,
     &               CHBORD,LITBOR,TBOR,ATBOR,BTBOR,COLOR,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:SET_BND')
        DEALLOCATE(IKLE_BND)
        DEALLOCATE(IKLES_BND)
        DEALLOCATE(LIHBOR)
        DEALLOCATE(LIUBOR)
        DEALLOCATE(LIVBOR)
        DEALLOCATE(HBOR)
        DEALLOCATE(UBOR)
        DEALLOCATE(VBOR)
        DEALLOCATE(CHBORD)
        DEALLOCATE(LITBOR)
        DEALLOCATE(TBOR)
        DEALLOCATE(ATBOR)
        DEALLOCATE(BTBOR)
        DEALLOCATE(COLOR)
      ENDIF

      DEALLOCATE(IKLE)
      DEALLOCATE(IKLES)
      DEALLOCATE(IPOBO)
      DEALLOCATE(KNOLG)
      DEALLOCATE(X)
      DEALLOCATE(Y)

      ALLOCATE(VAR_VALUE(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VAR_VALUE')
      DO ITIME=1,NTIMESTEP
        CALL GET_DATA_TIME(INFMT,INFID,ITIME-1,TIME,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:GET_DATA_TIME')
        DO IVAR=1,NVAR
          CALL GET_DATA_VALUE(INFMT,INFID,ITIME-1,VAR_NAME(IVAR),
     &                        VAR_VALUE,NPOIN,IERR)
          CALL CHECK_CALL(IERR,'CONVERT:GET_DATA_VALUE')

          VARNAME(1:16) = VAR_NAME(IVAR)
          VARNAME(17:32) = VAR_UNIT(IVAR)
          CALL ADD_DATA(OUTFMT,OUTFID,VARNAME,TIME,ITIME-1,
     &                  IVAR==1,VAR_VALUE,NPOIN,IERR)
          CALL CHECK_CALL(IERR,'CONVERT:ADD_DATA')
        ENDDO
      ENDDO
      DEALLOCATE(VAR_VALUE)

      IF(BOUNDFILE(1:1).NE.' ') THEN
        CALL CLOSE_BND(OUTFMT,OUTFID,IERR)
        CALL CHECK_CALL(IERR,'CONVERT:CLOSE_BND:OUT')
      ENDIF
      CALL CLOSE_MESH(INFMT,INFID,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:CLOSE_MESH:IN')
      CALL CLOSE_MESH(OUTFMT,OUTFID,IERR)
      CALL CHECK_CALL(IERR,'CONVERT:CLOSE_MESH:OUT')

      END SUBROUTINE
!
!-----------------------------------------------------------------------
!
      SUBROUTINE EXTRACT_BND_EDGES(IKLE, N, IKLE_BND, NELEBD, IERR)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!brief   Extract the boundary edges of a mesh given its connectivity.
!+       The mesh is assumed to be a 2D mesh with triangular elements.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE            |-->| Mesh connectivity table
!| N               |-->| Size of the connectivity table
!| IKLE_BND        |<->| Mesh connectivity table for the boundary edges
!| NELEBD          |-->| Number of boundary edges
!| IERR            |<--| Error code, 0 if no error
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: N, NELEBD
      INTEGER, INTENT(IN) :: IKLE(N)
      INTEGER, INTENT(INOUT) :: IKLE_BND(NELEBD)
      INTEGER, INTENT(OUT) :: IERR
      INTEGER :: EDGES(N*2)
      INTEGER :: K1(N), K2(N)
      INTEGER(KIND=8) :: EDGE_IDS(N), TMP_EDGE_IDS(N)
      INTEGER(KIND=8), ALLOCATABLE :: UNIQUE_EDGES(:)
      INTEGER :: I, J, NPOIN
      LOGICAL :: MASK(N)
      REAL :: START, STOP

      ! Build the edge list
      DO I = 0, N-1, 3
        DO J = 1, 2
          EDGES(2*(I+J-1)+1) = IKLE(I+J)
          EDGES(2*(I+J-1)+2) = IKLE(I+J+1)
        END DO
        EDGES(2*(I+2)+1) = IKLE(I+3)
        EDGES(2*(I+2)+2) = IKLE(I+1)
      END DO

      ! Combine edge points into IDs
      K1 = MIN(EDGES(1:N*2-1:2), EDGES(2:N*2:2))
      K2 = MAX(EDGES(1:N*2-1:2), EDGES(2:N*2:2))
      EDGE_IDS = IOR(ISHFT(INT(K1, KIND=8), 32), INT(K2, KIND=8))

      ! Sort the edge IDs
      TMP_EDGE_IDS = EDGE_IDS
      CALL MERGE_SORT(TMP_EDGE_IDS,1,N+1,EDGE_IDS)

      ! Cull duplicate IDs...
      MASK(2:N-1) = EDGE_IDS(2:N-1)/=EDGE_IDS(1:N-2)
     &              .AND. EDGE_IDS(2:N-1)/=EDGE_IDS(3:N)
      ! ...including the first and last ones
      MASK(1) = EDGE_IDS(1)/=EDGE_IDS(2)
      MASK(N) = EDGE_IDS(N)/=EDGE_IDS(N-1)
      ! Extract unique edge IDs
      UNIQUE_EDGES = PACK(EDGE_IDS, MASK)
      IF (SIZE(UNIQUE_EDGES) /= NELEBD) THEN
        IERR = -1
        WRITE(ERROR_MESSAGE,*) 
        WRITE(ERROR_MESSAGE,*) 'ERROR: INCORRECT NUMBER OF BOUNDARY '//
     &   'EDGES: EXPECTED ',TRIM(I2CHAR(NELEBD)),
     &   ', FOUND ',TRIM(I2CHAR(SIZE(UNIQUE_EDGES)))
        RETURN
      ENDIF

      ! Decode edge IDs to get their corresponding point IDs
      IKLE_BND(1:2*NELEBD-1:2) = ISHFT(UNIQUE_EDGES, -32)
      IKLE_BND(2:2*NELEBD:2) = IAND(UNIQUE_EDGES, Z'FFFFFFFF')
      DEALLOCATE(UNIQUE_EDGES)

      END SUBROUTINE
!
!-----------------------------------------------------------------------
!
      SUBROUTINE POINT2SEG_BND_TYPES(IKLE_BND, NELEBD, NBOR, LIHBOR,
     &                               LIUBOR, LIVBOR, LITBOR,IERR)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!brief    Convert node boundary condition types to segment boundary
!+        condition types
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE_BND          |-->| Boundary connectivity on segments
!| NELEBD            |-->| Number of boundary elements
!| NBOR              |-->| Boundary numbering
!| LIHBOR            |<->| Boundary types on depth
!| LIUBOR            |<->| Boundary types on U
!| LIVBOR            |<->| Boundary types on V
!| LITBOR            |<->| Boundary types on tracer
!| IERR              |<--| Error code, 0 if no error
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTEGER, INTENT(IN) :: IKLE_BND(NELEBD)
      INTEGER, INTENT(IN) :: NELEBD
      INTEGER, INTENT(IN) :: NBOR(NELEBD)
      INTEGER, INTENT(INOUT) :: LIHBOR(NELEBD)
      INTEGER, INTENT(INOUT) :: LIUBOR(NELEBD)
      INTEGER, INTENT(INOUT) :: LIVBOR(NELEBD)
      INTEGER, INTENT(INOUT) :: LITBOR(NELEBD)
      INTEGER, INTENT(OUT) :: IERR
      INTEGER :: TMP_LIHBOR(NELEBD)
      INTEGER :: TMP_LIUBOR(NELEBD)
      INTEGER :: TMP_LIVBOR(NELEBD)
      INTEGER :: TMP_LITBOR(NELEBD)
      INTEGER :: I, J, P1, P2, I1, I2

      TMP_LIHBOR = LIHBOR
      TMP_LIUBOR = LIUBOR
      TMP_LIVBOR = LIVBOR
      TMP_LITBOR = LITBOR
      DO I=1,NELEBD
        ! Iterate over each segment and set its boundary type depending
        ! on those of its nodes
        P1 = IKLE_BND((I-1)*2+1)
        P2 = IKLE_BND((I-1)*2+2)
        I1 = -1
        I2 = -1
        ! Find the node indices in the boundary array
        DO J = 1, NELEBD
          IF (NBOR(J).EQ.P1) THEN
            I1 = J
          ELSEIF (NBOR(J).EQ.P2) THEN
            I2 = J
          ENDIF
          IF (I1.NE.-1.AND.I2.NE.-1) EXIT
        ENDDO
        IF (I1.EQ.-1.OR.I2.EQ.-1) THEN
          IERR = -1
          WRITE(ERROR_MESSAGE,*) 'ERROR IN '//
     &     'IKLE_BND FOR SEGMENT ',TRIM(I2CHAR(NELEBD)),':',ACHAR(10)//
     &     '    P1=',P1,' P2=',P2,ACHAR(10)//
     &     '    I1=',I1,' I2=',I2
          RETURN
        ENDIF
        ! Set the segment boundary types for each boundary kind
        CALL GET_SEG_BND_TYPE(TMP_LIHBOR(I1),TMP_LIHBOR(I2),LIHBOR(I))
        CALL GET_SEG_BND_TYPE(TMP_LIUBOR(I1),TMP_LIUBOR(I2),LIUBOR(I))
        CALL GET_SEG_BND_TYPE(TMP_LIVBOR(I1),TMP_LIVBOR(I2),LIVBOR(I))
        CALL GET_SEG_BND_TYPE(TMP_LITBOR(I1),TMP_LITBOR(I2),LITBOR(I))
      ENDDO
      END SUBROUTINE
!
!-----------------------------------------------------------------------
!
      SUBROUTINE GET_SEG_BND_TYPE(BND_TYP_P1,BND_TYP_P2,BND_TYP_SEG)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!brief    Get a segment boundary type depending on those of its points
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BND_TYP_P1        |-->| First point boundary type
!| BND_TYP_P2        |-->| Second point boundary type
!| BND_TYP_SEG       |<--| Segment boundary type
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: BND_TYP_P1
        INTEGER, INTENT(IN) :: BND_TYP_P2
        INTEGER, INTENT(OUT):: BND_TYP_SEG
  
        IF(BND_TYP_P1.NE.2.AND.BND_TYP_P2.NE.2) THEN
          IF(BND_TYP_P1.LT.BND_TYP_P2) THEN
            BND_TYP_SEG = BND_TYP_P1
          ELSE
            BND_TYP_SEG = BND_TYP_P2
          ENDIF
        ELSE IF (BND_TYP_P1.EQ.2.AND.BND_TYP_P2.EQ.2) THEN
          BND_TYP_SEG = 2
        ELSE
          BND_TYP_SEG = BND_TYP_P2
        ENDIF
        END SUBROUTINE
!
!-----------------------------------------------------------------------
!
      END MODULE CONVERTER
