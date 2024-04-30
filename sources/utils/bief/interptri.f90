!                   ****************
                    MODULE INTERPTRI
!                   ****************
!
!***********************************************************************
! BIEF
!***********************************************************************
!
      USE DECLARATIONS_SPECIAL
      USE BIEF_DEF
!
      IMPLICIT NONE
!
!----------------------------------------------------------------------
!
      ! Definition of data types
      TYPE INTERPDATA
        ! Data for interpolation
        DOUBLE PRECISION, POINTER, DIMENSION(:,:) :: WEIGHTS
        INTEGER, DIMENSION(:,:), POINTER :: POINTLIST
        LOGICAL, DIMENSION(:), POINTER :: MASKARR
        INTEGER :: NRCELLLOC
      END TYPE
!
!----------------------------------------------------------------------
      PRIVATE

      PUBLIC :: INTERPDATA, INTERP_POINT_PREPARE, INTERP_POINT, &
        COPY_ARR, COPY_ARR_INT

      SAVE

      CONTAINS

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!                         INTERPOLATION ROUTINES
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!                   *******************************
                    SUBROUTINE INTERP_POINT_PREPARE &
!                   *******************************
!
     (XINT,YINT,NPINT,INTVAR,INTERP_METHOD,MESH2D,MODNAME,PROTYP,SPHERI)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Determines weight factors for interpolation
!
!           Note: May be slow for large number of output points
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]      XINT   X coordinates to interpolate
!>@param[in]      YINT   Y coordinates to interpolate
!>@param[in]      NPINT  Number of points to interpolate
!>@param[in]      XINT   Structure with coordinates to use
!>@param[in,out]  INTVAR Structure with data for interpolation
!>@param[in]      INTERPM 1 if linear interpolation, 0 if nearest
!                               neighbour interpolation 
!>@param[in]      MESH2D Structure with the 2d mesh
!>@param [in]     MODNAME Name of the calling module
!>@param[in]      PROTYP Spatial projection type (3: longitude/latitude)
!>@param[in]      SPHERI If YES, TOMAWAC results are computed
!                        in longitude/latitude (SPHERICAL COORDINATES)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPINT
      DOUBLE PRECISION, INTENT(IN) :: XINT(NPINT),YINT(NPINT)
      TYPE(INTERPDATA), INTENT(INOUT) :: INTVAR

      INTEGER, INTENT(IN) :: INTERP_METHOD
      TYPE(BIEF_MESH), INTENT(IN) :: MESH2D
      CHARACTER(LEN=6), INTENT(IN) :: MODNAME
      INTEGER, INTENT(IN) :: PROTYP
      LOGICAL, INTENT(IN) :: SPHERI
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,J2,J3

      LOGICAL INTRI
      DOUBLE PRECISION XP,YP,W1,W2,W3,W
      DOUBLE PRECISION, DIMENSION(3) :: XTRI,YTRI
      INTEGER, POINTER, DIMENSION(:) :: IKLE2
      INTEGER NELEM2
!
!-----------------------------------------------------------------------
!
      ! Preparation
      NELEM2 = MESH2D%NELEM
      IKLE2=>MESH2D%IKLE%I
      INTVAR%POINTLIST  = 0
      INTVAR%WEIGHTS = 0.D0

! Loop over all points that need to interpolated
      IF(INTERP_METHOD.EQ.1) THEN
        DO I=1,NPINT
          XP = XINT(I)
          YP = YINT(I)

          ! Loop over all elements in the mesh
          DO J=1,NELEM2
            J2 = J + NELEM2
            J3 = J + 2*NELEM2

            ! Get coordinates of the triangle
            XTRI(1) = MESH2D%X%R(IKLE2(J))
            XTRI(2) = MESH2D%X%R(IKLE2(J2))
            XTRI(3) = MESH2D%X%R(IKLE2(J3))
            YTRI(1) = MESH2D%Y%R(IKLE2(J))
            YTRI(2) = MESH2D%Y%R(IKLE2(J2))
            YTRI(3) = MESH2D%Y%R(IKLE2(J3))

            ! Check if a point is in a trinagle
            CALL IN_TRIANGLE(XP,YP,XTRI,YTRI,INTRI,MODNAME,PROTYP,SPHERI)

            IF(INTRI) THEN
              ! Store points
              INTVAR%POINTLIST(I,1) = IKLE2(J)
              INTVAR%POINTLIST(I,2) = IKLE2(J2)
              INTVAR%POINTLIST(I,3) = IKLE2(J3)
              ! Determine weights for linear interpolation
              ! Area  p-2-3
              XTRI(1) = XP
              YTRI(1) = YP
              CALL TRI_AREA(XTRI,YTRI,W1)
              ! Area p-1-3: point
              XTRI(2) = MESH2D%X%R(IKLE2(J))
              YTRI(2) = MESH2D%Y%R(IKLE2(J))
              CALL TRI_AREA(XTRI,YTRI,W2)
              ! Area p-1-2: point
              XTRI(3) = MESH2D%X%R(IKLE2(J2))
              YTRI(3) = MESH2D%Y%R(IKLE2(J2))
              CALL TRI_AREA(XTRI,YTRI,W3)
              W = W1 + W2 + W3
              ! Linear interpolation
              INTVAR%WEIGHTS (I,1) = W1/W
              INTVAR%WEIGHTS (I,2) = W2/W
              INTVAR%WEIGHTS (I,3) = W3/W
              ! Continue to next point of the list
              EXIT
            ENDIF
          ENDDO
        ENDDO
      ELSEIF(INTERP_METHOD.EQ.0) THEN
        ! Store the index of the nearest node
        CALL NEAREST_NODE(INTVAR%POINTLIST,XINT,YINT,MESH2D%X%R, &
                          MESH2D%Y%R,NPINT,MESH2D%NPOIN)
        ! Set the weight of the nearest node to 1 and others to 0
        DO I=1,NPINT
          ! we need to assign I2 and I3 too, otherwise output
          ! interpolation will not work
          INTVAR%POINTLIST(I,2) = INTVAR%POINTLIST(I,1)
          INTVAR%POINTLIST(I,3) = INTVAR%POINTLIST(I,1)
          INTVAR%WEIGHTS(I,1) = 1.D0
        ENDDO
      ELSE
        WRITE(LU,*) 'UNKNOWN INTERPOLATION METHOD FOR TIME SERIES'
        WRITE(LU,*) 'USE 0 (NEAREST NEIGHBOR) OR 1 (LINEAR)'
        CALL PLANTE(1)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE INTERP_POINT_PREPARE

!                   ***********************
                    SUBROUTINE INTERP_POINT &
!                   ***********************
!
      (INTVAR,NRPOINTS,DATA_IN,DATA_OUT,OUT_SIZE,ISDIR)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Interpolates data by applying the weight factors determined
!           earlier
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]      INTVAR   Structure with data for interpolation
!>@param[in]      NRPOINTS Size of the input data
!>@param[in]      DATA_IN  Data to interpolate
!>@param[in,out]  DATA_OUT Interpolated data
!>@param[in]      OUT_SIZE Size of the output data
!>@param[in]      NRPOINTS Size of the input data
!>@param[in]      ISDIR    Indicates whether data contains directions
!                          Directions are assumed to be in degrees
!                          The method works for nautical and cartesian convention
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(INTERPDATA), INTENT(IN) :: INTVAR
      INTEGER, INTENT(IN) :: NRPOINTS,OUT_SIZE
      LOGICAL, INTENT(IN) :: ISDIR
      DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: DATA_IN
      DOUBLE PRECISION, DIMENSION(OUT_SIZE), INTENT(INOUT):: DATA_OUT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,I1,I2,I3
      DOUBLE PRECISION, DIMENSION(NRPOINTS) :: TEMP_ARR
      DOUBLE PRECISION COSDIR,SINDIR
      DOUBLE PRECISION, PARAMETER :: PI = 4.D0 * ATAN( 1.D0 )
      DOUBLE PRECISION, PARAMETER :: RADDEG = 180.D0/PI
      DOUBLE PRECISION, PARAMETER :: DEGRAD = PI/180.D0
!
!-----------------------------------------------------------------------
!
      DATA_OUT = 0.D0

      ! Loop over all coordinates
      DO I=1,NRPOINTS
        I1 = INTVAR%POINTLIST(I,1)
        I2 = INTVAR%POINTLIST(I,2)
        I3 = INTVAR%POINTLIST(I,3)

        ! Check for valid point
        IF(I1.GT.0 .AND. I2.GT.0 .AND. I3.GT.0) THEN
        ! Perform interpolation by matrix vector product
          IF (.NOT.ISDIR) THEN
            TEMP_ARR(I) = INTVAR%WEIGHTS(I,1)*DATA_IN(I1) +  &
                          INTVAR%WEIGHTS(I,2)*DATA_IN(I2) +  &
                          INTVAR%WEIGHTS(I,3)*DATA_IN(I3)
          ELSE
            COSDIR = INTVAR%WEIGHTS(I,1)*COS(DEGRAD*DATA_IN(I1)) +  &
                     INTVAR%WEIGHTS(I,2)*COS(DEGRAD*DATA_IN(I2)) +  &
                     INTVAR%WEIGHTS(I,3)*COS(DEGRAD*DATA_IN(I3))
            SINDIR = INTVAR%WEIGHTS(I,1)*SIN(DEGRAD*DATA_IN(I1)) +  &
                     INTVAR%WEIGHTS(I,2)*SIN(DEGRAD*DATA_IN(I2)) +  &
                     INTVAR%WEIGHTS(I,3)*SIN(DEGRAD*DATA_IN(I3))
            TEMP_ARR(I) = RADDEG*ATAN2(SINDIR,COSDIR)
          ENDIF
        ENDIF
      ENDDO
      ! Copy data to right array
      CALL COPY_ARR(TEMP_ARR,DATA_OUT,INTVAR%MASKARR,1)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE INTERP_POINT

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!                        TRIANGLE ROUTINES
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!                   **********************
                    SUBROUTINE IN_TRIANGLE &
!                   **********************
!
      (XP,YP,XTRI,YTRI,INTRI,MODNAME,PROTYP,SPHERI)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Checks if a point is inside a triangle
!
!          Reference: http://www.blackpawn.com/texts/pointinpoly/
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     XP    x-coordinates of the point
!>@param[in]     YP    y-coordinates of the point
!>@param[in]     XTRI  x-coordinates of the triangle
!>@param[in]     YTRI  y-coordinates of the triangle
!>@param[in,out] INTRI true if the point is in a triangle
!>@param [in]    MODNAME Name of the calling module
!>@param[in]     PROTYP Spatial projection type (3: longitude/latitude)
!>@param[in]     SPHERI If YES, TOMAWAC results are computed
!                       in longitude/latitude (SPHERICAL COORDINATES)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: XP,YP
      DOUBLE PRECISION, INTENT(IN), DIMENSION(3) :: XTRI,YTRI
      LOGICAL, INTENT(INOUT) :: INTRI
      CHARACTER(LEN=6), INTENT(IN) :: MODNAME
      INTEGER, INTENT(IN) :: PROTYP
      LOGICAL, INTENT(IN) :: SPHERI
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, DIMENSION(2) :: V0,V1,V2
      DOUBLE PRECISION DOT00,DOT01,DOT02,DOT11,DOT12,INV_DENOM,U,V
      DOUBLE PRECISION R,PIR,TWOPIR
      LOGICAL :: IDLCORRECT = .FALSE.
!
!-----------------------------------------------------------------------
!
      IF(MODNAME(1:3).EQ.'WAC') THEN
        PIR = 180.D0
      ELSE
        R = 6370000.D0
        PIR = 4.D0 * ATAN(1.D0) * R
      ENDIF
      TWOPIR = 2.D0 * PIR

      ! Correct the coordinates on either parts of the IDL
      ! only for MERCATOR (2) or LAT/LON (3) projections
      IF(PROTYP.GT.1.OR.(MODNAME(1:3).EQ.'WAC'.AND.SPHERI)) THEN
        IDLCORRECT = .TRUE.
      ENDIF

!     Compute vectors
      V0(1) = XTRI(3) - XTRI(1)
      V0(2) = YTRI(3) - YTRI(1)
      V1(1) = XTRI(2) - XTRI(1)
      V1(2) = YTRI(2) - YTRI(1)
      V2(1) = XP - XTRI(1)
      V2(2) = YP - YTRI(1)

      IF(IDLCORRECT) THEN
        IF(V0(1).GT.PIR) THEN
          V0(1) = V0(1) - TWOPIR
        ELSEIF(V0(1).LT.-PIR) THEN
          V0(1) = V0(1) + TWOPIR
        ENDIF
        IF(V1(1).GT.PIR) THEN
          V1(1) = V1(1) - TWOPIR
        ELSEIF(V1(1).LT.-PIR) THEN
          V1(1) = V1(1) + TWOPIR
        ENDIF
        IF(V2(1).GT.PIR) THEN
          V2(1) = V2(1) - TWOPIR
        ELSEIF(V2(1).LT.-PIR) THEN
          V2(1) = V2(1) + TWOPIR
        ENDIF
      ENDIF

!     Compute dot products
      DOT00 = DOT_PRODUCT(V0,V0)
      DOT01 = DOT_PRODUCT(V0,V1)
      DOT02 = DOT_PRODUCT(V0,V2)
      DOT11 = DOT_PRODUCT(V1,V1)
      DOT12 = DOT_PRODUCT(V1,V2)

!     Compute barycentric coordinates
      INV_DENOM = 1.D0 / (DOT00 * DOT11 - DOT01 * DOT01)
      U = (DOT11 * DOT02 - DOT01 * DOT12) * INV_DENOM
      V = (DOT00 * DOT12 - DOT01 * DOT02) * INV_DENOM

!     Check if point is in the triangle
      INTRI = (U.GE.0.D0).AND.(V.GE.0.D0).AND.(U+V.LE.1.D0)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE IN_TRIANGLE

!                   *******************
                    SUBROUTINE TRI_AREA &
!                   *******************
!
      (XTRI,YTRI,AREA)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Computes the area of a triangle
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in,out] XTRI x-coordinates of the triangle
!>@param[in]     YTRI y-coordinates of the triangle
!>@param[in]     AREA area of the triangle
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN), DIMENSION(3) :: XTRI,YTRI
      DOUBLE PRECISION, INTENT(INOUT) :: AREA
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION P1,P2
!
!-----------------------------------------------------------------------
!
      P1 = (XTRI(1)-XTRI(3))*(YTRI(2)-YTRI(1))
      P2 = (XTRI(1)-XTRI(2))*(YTRI(3)-YTRI(1))
      AREA = 0.5D0*ABS(P1-P2)
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE TRI_AREA
      
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!                         COPY ROUTINES
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!                   *******************
                    SUBROUTINE COPY_ARR &
!                   *******************
!
      (DATAIN,DATAOUT,MASKARR,NRCOPY)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Copies data to an array, eliminating masks
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     DATAIN  Input data
!>@param[in,out] DATAOUT Output data
!>@param[in]     MAKSARR Mask to apply to the data
!>@param[in]     NRCOPY  Number of copies that need to be made of the
!                        data
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, DIMENSION(:), INTENT(IN) :: DATAIN
      DOUBLE PRECISION, DIMENSION(:), INTENT(INOUT) :: DATAOUT
      LOGICAL, DIMENSION(:),INTENT(IN) :: MASKARR
      INTEGER, INTENT(IN) :: NRCOPY
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,N
!
!-----------------------------------------------------------------------
!
      N = 1
      DO J=1,NRCOPY
        DO I=1,SIZE(DATAIN)
          IF(MASKARR(I)) THEN
            DATAOUT(N) = DATAIN(I)
            N = N + 1
          ENDIF
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE COPY_ARR

!                   ***********************
                    SUBROUTINE COPY_ARR_INT &
!                   ***********************
!
      (DATAIN,DATAOUT,MASKARR,NRCOPY,IS3D)
!
!***********************************************************************
! BIEF
!***********************************************************************
!
!>@brief    Copies data to an array, eliminating masks
!
!history WA BREUGEM (IMDC)
!+        1/09/2020
!+
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     DATAIN  Input data
!>@param[in,out] DATAOUT Output data
!>@param[in]     MAKSARR Mask to apply to the data
!>@param[in]     NRCOPY  Number fo copies that need to be made of the
!                        data
!>@param[in]     IS3D (optional) If true, each layer gets a new number
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, DIMENSION(:), INTENT(IN) :: DATAIN
      INTEGER, DIMENSION(:), INTENT(INOUT) :: DATAOUT
      LOGICAL, DIMENSION(:), INTENT(IN) :: MASKARR
      INTEGER, INTENT(IN) :: NRCOPY
      LOGICAL, OPTIONAL, INTENT(IN) :: IS3D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,N,J,NPOIN,NRADD
!
!-----------------------------------------------------------------------
!
      N = 1
      NPOIN = SIZE(DATAIN)
      NRADD = 0
      IF(PRESENT(IS3D)) THEN
        IF(IS3D) THEN
          NRADD = NPOIN
        ENDIF
      ENDIF
      DO J=1,NRCOPY
        DO I=1,NPOIN
          IF(MASKARR(I)) THEN
            DATAOUT(N) = DATAIN(I)+ (J-1)*NRADD
            N = N + 1
          ENDIF
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE COPY_ARR_INT


      END MODULE INTERPTRI
