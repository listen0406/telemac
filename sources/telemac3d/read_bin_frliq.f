!                   *************************
                    SUBROUTINE READ_BIN_FRLIQ
!                   *************************
!
     &(Q,VARNAME,AT,NFIC,FFORMAT,FOUND)
!
!***********************************************************************
! TELEMAC3D   V7P2                                        02/09/2016
!***********************************************************************
!
!brief    READS AND INTERPOLATES VALUES FROM A BINARY BOUNDARY DATA
!+        FILE, AS A 2D OR 3D SPECIAL BINARY FILE.
!+        INTERPOLATION IS BOTH IN TIME AND IN THE VERTICAL
!+        WHEN REQUIRED (EXCEPT WHEN NAME IS ELEVATION)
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
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TELEMAC3D, ONLY : NPOIN3,NPLAN,NPOIN2,MESH2D,
     &                                   NBOR2,NPTFR2,Z,NUMLIQ,
     &                                   DEJA_BORDBIN_CHECK,
     &                                   DEJA_BORDBIN_WARN  
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE INTERFACE_HERMES
      
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=16), INTENT(IN)      :: VARNAME
      DOUBLE PRECISION, INTENT(IN)       :: AT
      DOUBLE PRECISION, INTENT(INOUT)    :: Q(NPOIN3)
      INTEGER         , INTENT(IN)       :: NFIC
      CHARACTER(LEN=8), INTENT(IN)       :: FFORMAT
      LOGICAL,DIMENSION(NPTFR2), INTENT(INOUT)  ::  FOUND
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     LOCAL VARIABLES RELATIVE TO THE BINARY FILE
      INTEGER :: NPOINBND,NPOIN2BND,NPLANBND,NVAR,IZ, NDP
      INTEGER :: J,JINF,JSUP,IVAR,KK,IERR,IPTFR3
      INTEGER :: IPOIN2,IPOIN3,IPOB,IPTFR2,JSF,JJ,N
      DOUBLE PRECISION ZINF,ZSUP,COEFF,ZSF,ZF
      CHARACTER(LEN=16), ALLOCATABLE :: BNAMES(:)
      CHARACTER(LEN=16), ALLOCATABLE :: BUNIT(:)
      CHARACTER(LEN=16) :: ZNAME
!
      INTEGER, ALLOCATABLE :: IKLE(:)
      DOUBLE PRECISION, ALLOCATABLE :: VARVALUE(:)
      DOUBLE PRECISION, ALLOCATABLE :: ZVALUE(:)
      LOGICAL :: VAR_EXIST

!
!-----------------------------------------------------------------------
!
!     INITIALISE THE ARRAY TO BE FILLED
      DO J=1,NPOIN3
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
!     GET THE NUMBER OF POINTS IN THE 3-D BOUNDARY FILE
!
      CALL GET_MESH_NPOIN(FFORMAT,NFIC,QUADRANGLE_ELT_TYPE,
     &                    NPOINBND,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ: GET_MESH_NPOIN")
      NDP = 1


!
!-----------------------------------------------------------------------
!
!     Check that the requiered variable exists

      CALL CHECK_VAR_EXIST(FFORMAT,NFIC,VAR_EXIST,VARNAME,IERR)
      IF (.NOT.VAR_EXIST) THEN
        FOUND = .FALSE.
        RETURN
      ENDIF


!-----------------------------------------------------------------------
!
!     ALLOCATE TWO ARRAYS TO STORE THE VARIABLE VALUES AND THE
!     ELEVATION VALUES
!
      ALLOCATE(VARVALUE(NPOINBND),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ: VARVALUE")
      ALLOCATE(ZVALUE(NPOINBND),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ: ZVALUE")

!-----------------------------------------------------------------------
!
!     STORE THE VARIABLE VALUES IN VARVALUE
!
      CALL FIND_VARIABLE(FFORMAT,NFIC,VARNAME,VARVALUE,NPOINBND,IERR,
     &                   TIME=AT,EPS_TIME=1.D-6,OFFSET=TEL_OFFSET)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ: FIND_VARIABLE")
!
!-----------------------------------------------------------------------
!
!     GET THE IKLE VALUES IN THE BOUNDARY FILE
!     IN THE BOUNDARY FILE, IKLE IS THE GLOBAL NUMBER OF THE BOTTOM
!     POINT AT THE SAME 2D LOCATION ON EVERY LAYER
!
      ALLOCATE(IKLE(NPOINBND),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ: IKLE")

      CALL GET_MESH_CONNECTIVITY
     &(FFORMAT,NFIC,POINT_ELT_TYPE,IKLE,NPOINBND,NDP,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ2D:  GET_MESH_CONNECTIVITY")

      !CHECK THAT POINTS IN IKLE ARE INDEED ON THE BOUNDARY
      IF (.NOT.DEJA_BORDBIN_CHECK) THEN
        CALL READ_BIN_CHECK_IKLE(IKLE,NPOINBND,MESH2D,NPTFR2)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     GET THE NUMBER OF PLANES IN THE BOUNDARY FILE
!
      CALL GET_MESH_NPLAN(FFORMAT,NFIC,NPLANBND,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ: GET_MESH_NPLAN")
!
!-----------------------------------------------------------------------
!
!     DEDUCE THE 2D NUMBER OF POINTS IN THE BOUNDARY FILE
!
      NPOIN2BND = NPOINBND/NPLANBND
!
!-----------------------------------------------------------------------
!
!     GET THE NUMBER OF VARIABLES IN THE BOUNDARY FILE
!     THEN ALLOCATE TWO ARRAYS AND STORE THE VARIABLES
!     NAMES AND UNITS IN THEM
!
      CALL GET_DATA_NVAR(FFORMAT,NFIC,NVAR,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ: GET_DATA_NVAR")

      ALLOCATE(BNAMES(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ: BNAMES")
      ALLOCATE(BUNIT(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,"READ_BIN_FRILQ: BUNIT")

      CALL GET_DATA_VAR_LIST(FFORMAT,NFIC,NVAR,BNAMES,BUNIT,IERR)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ: GET_DATA_VAR_LIST")

!-----------------------------------------------------------------------
!
!     GET THE INDEX OF THE VARIABLE ELEVATION, CHECK IT WAS FOUND
!     AND STORE IT IN THE ZVALUE ARRAY
!
      IZ = 0
      DO IVAR=1,NVAR
        IF(BNAMES(IVAR).EQ.'ELEVATION Z     ') THEN
          IZ = IVAR
          ZNAME = 'ELEVATION Z'
        ENDIF
        IF(BNAMES(IVAR).EQ.'COTE Z          ') THEN
          IZ = IVAR
          ZNAME = 'COTE Z'
          EXIT
        ENDIF
      ENDDO

      IF( IZ.EQ.0 ) THEN
        WRITE(LU,*) "READ_BIN_FRILQ : "//ZNAME//" Z IS MISSING"
        CALL PLANTE(1)
        STOP
      ENDIF
      CALL FIND_VARIABLE(FFORMAT,NFIC,ZNAME,ZVALUE,NPOINBND,IERR,
     &                   TIME=AT,EPS_TIME=1.D-6,OFFSET=TEL_OFFSET)
      CALL CHECK_CALL(IERR,"READ_BIN_FRILQ: FIND_VARIABLE Z")

!-----------------------------------------------------------------------
!
!     IN CASE VARNAME IS THE ELEVATION, GET
!     THE VALUES OF ELEVATION AT THE FREE-SURFACE ONLY
!
      IF(VARNAME(1:11).EQ.'ELEVATION Z'.AND.IZ.NE.0) THEN
        ! LOOP ON THE 2D BOUNDARY POINTS
        DO IPTFR2=1,NPTFR2
          IF(NUMLIQ%I(IPTFR2).EQ.0) CYCLE
          IPOIN2 = NBOR2%I(IPTFR2)
          N=IPOIN2
          IF(NCSIZE.GT.1) N=MESH2D%KNOLG%I(IPOIN2) ! 2D NODE NUMBER
          ! FIND THE CORRESPONDING BOTTOM POINT IPOB
          ! THE BOUNDARY FILE: IT HAS THE FIRST MATCHING IKLE
          IPOB = 0
          DO KK = 1,NPOIN2BND
            IF(IKLE(KK).EQ.N) THEN
              IPOB = KK
              EXIT
            ENDIF
          ENDDO
          IF( IPOB.EQ.0) THEN
            IF (.NOT.DEJA_BORDBIN_WARN) THEN
              WRITE(LU,105) N
105           FORMAT(1X,'WARNING: READ_BIN_FRLIQ: NODE',I8,/,
     &        1X,'   MISSING IN',/,
     &        1X,'   THE BINARY BOUNDARY DATA FILE')
            ENDIF
            FOUND(IPTFR2) = .FALSE.
            CYCLE
          ELSE
            FOUND(IPTFR2) = .TRUE.
          ENDIF
          ! STORE THE VALUE OF THE ELEVATION ON THE FREE-SURFACE LAYER
          ! OF THE BOUNDARY POINTS
          IPOIN3 = (NPLAN-1)*NPOIN2+IPOIN2
          IPTFR3 = (NPLAN-1)*NPTFR2+IPTFR2
          Q(IPTFR3) = VARVALUE(IPOB + (NPLANBND-1)*NPOIN2BND)
        ENDDO
      ELSE
!-----------------------------------------------------------------------
!
!     INTERPOLATE THE VARIABLE BETWEEN THE PLANES OF THE BOUNDARY FILE
!
        DO IPTFR2=1,NPTFR2
          FOUND(IPTFR2) = .FALSE.
          IF(NUMLIQ%I(IPTFR2).EQ.0) CYCLE
          IPOIN2 = NBOR2%I(IPTFR2)
          N=IPOIN2
          IF(NCSIZE.GT.1) N=MESH2D%KNOLG%I(IPOIN2) ! 2D NODE NUMBER
          ! FIND THE CORRESPONDING BOTTOM POINT IPOB
          ! THE BOUNDARY FILE: IT HAS THE FIRST MATCHING IKLE
          IPOB = 0
          DO KK = 1,NPOIN2BND
            IF(IKLE(KK).EQ.N) THEN
              IPOB = KK
              EXIT
            ENDIF
          ENDDO
          IF( IPOB.EQ.0) THEN
            IF (.NOT.DEJA_BORDBIN_WARN) THEN
              WRITE(LU,105) N
            ENDIF
            FOUND(IPTFR2) = .FALSE.
            CYCLE
          ELSE
            FOUND(IPTFR2) = .TRUE.
          ENDIF
          ! STORE THE VALUE OF THE VARIABLE ON ALL THE BOUNDARY POINTS
          DO J = 1,NPLAN
            COEFF = 0.D0
            IPOIN3 = (J-1)*NPOIN2+IPOIN2
            IPTFR3 = (J-1)*NPTFR2+IPTFR2
            ! THE NUMBER OF PLANES IN THE BINARY FILE
            ! MAY NOT BE THE SAME AS IN OUR MESH
            ! SO WE NEED TO INTERPOLATE ON THE VERTICAL
            IF( NPLANBND.GT.1 ) THEN
              ZF = ZVALUE(IPOB)
              JSF = IPOB + (NPLANBND-1)*NPOIN2BND
              ZSF = ZVALUE(JSF)
              ! CLIP ON THE BOTTOM
              IF( Z(IPOIN3).LE.ZF ) THEN
                Q(IPTFR3) = VARVALUE(IPOB)
              ! CLIP ON THE FREE-SURFACE
              ELSEIF( Z(IPOIN3).GE.ZSF ) THEN
                Q(IPTFR3) = VARVALUE(JSF)
              ! INTERPOLATION
              ELSE
                DO JJ = 1,NPLANBND-1
                  JINF = IPOB + (JJ-1)*NPOIN2BND
                  ZINF = ZVALUE(JINF)
                  JSUP = IPOB + JJ*NPOIN2BND
                  ZSUP = ZVALUE(JSUP)
                  IF( Z(IPOIN3).LE.ZSUP.AND.Z(IPOIN3).GE.ZINF ) THEN
                    COEFF = ( Z(IPOIN3)-ZINF )/( ZSUP-ZINF )
                    Q(IPTFR3) = (1.D0-COEFF)*VARVALUE(JINF)
     &                        + COEFF*VARVALUE(JSUP)
                  ENDIF
                ENDDO
              ENDIF
            ENDIF ! NPLANBND.GT.1
          ENDDO
        ENDDO
      ENDIF
      DEJA_BORDBIN_CHECK = .TRUE.
      DEJA_BORDBIN_WARN  = .TRUE.

      DEALLOCATE(VARVALUE)
      DEALLOCATE(ZVALUE)
      DEALLOCATE(BNAMES)
      DEALLOCATE(BUNIT)
      DEALLOCATE(IKLE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
