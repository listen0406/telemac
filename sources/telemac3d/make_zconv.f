!> @brief COMPUTES ZCONV AND GRAZCO. THE ADVECTING FIELD WILL BE:
!!        UCONV-GRAV*DT*TETAU*TETAH*GRAD(ZCONV)
!!
!! @param[in,out] ZCONV     PIECE-WISE LINEAR FREE SURFACE AT NEW TIME STEP
!!                          WHOSE GRADIENT WILL BE A PIECE-WISE CONSTANT
!! @param[in,out] GRAZCO    GRADIENT OF ZCONV
!! @param[in]     ZFLATS    PIECE-WISE LINEAR FREE SURFACE AT OLD TIME STEP
!! @param[in]     DH
!! @param[in]     HN        DEPTH AT OLD TIME STEP
!! @param[in]     ZF        BOTTOM TOPOGRAPHY
!! @param[in]     TETAZCOMP COMPATIBILITY OF FREE-SURFACE GRADIENT
!! @param[in]     TETAH     IMPLICITATION ON DEPTH
!! @param[in]     NELEM2    NUMBER OF 2D ELEMENTS
!! @param[in]     NELMAX2
!! @param[in]     OPTBAN    OPTION FOR THE TREATMENT OF TIDAL FLATS
!! @param[in]     IKLE2
!! @param[in,out] MESH2D
      SUBROUTINE MAKE_ZCONV
     &(ZCONV,GRAZCO,ZFLATS,DH,HN,ZF,TETAZCOMP,TETAH,NELEM2,NELMAX2,
     & OPTBAN,IKLE2,MESH2D)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)            :: NELEM2,OPTBAN,NELMAX2
      INTEGER, INTENT(IN)            :: IKLE2(NELMAX2,3)
      DOUBLE PRECISION, INTENT(IN)   :: TETAH,TETAZCOMP
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: ZCONV,GRAZCO
      TYPE(BIEF_OBJ), INTENT(IN)     :: DH,ZFLATS,HN,ZF
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH2D
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,I1,I2,I3
      DOUBLE PRECISION C
!
!-----------------------------------------------------------------------
!
      DO IELEM=1,NELEM2
        ZCONV%R(IELEM          )=DH%R(IKLE2(IELEM,1))
        ZCONV%R(IELEM+  NELMAX2)=DH%R(IKLE2(IELEM,2))
        ZCONV%R(IELEM+2*NELMAX2)=DH%R(IKLE2(IELEM,3))
      ENDDO
      IF(ABS(1.D0-TETAZCOMP).GT.1.D-6) THEN
        C=(1.D0-TETAZCOMP)/TETAH
        IF(OPTBAN.EQ.1) THEN
!         FREE SURFACE PIECE-WISE LINEAR IN ZFLATS
          CALL OS('X=X+CY  ',X=ZCONV,Y=ZFLATS,C=C)
        ELSE
!         FREE SURFACE LINEAR
          DO IELEM=1,NELEM2
            I1=IKLE2(IELEM,1)
            I2=IKLE2(IELEM,2)
            I3=IKLE2(IELEM,3)
            ZCONV%R(IELEM          )=ZCONV%R(IELEM          )+
     &      C*(HN%R(I1)+ZF%R(I1))
            ZCONV%R(IELEM+  NELMAX2)=ZCONV%R(IELEM+  NELMAX2)+
     &      C*(HN%R(I2)+ZF%R(I2))
            ZCONV%R(IELEM+2*NELMAX2)=ZCONV%R(IELEM+2*NELMAX2)+
     &      C*(HN%R(I3)+ZF%R(I3))
          ENDDO
        ENDIF
      ENDIF
!
!     COMPUTING THE GRADIENT OF ZCONV
!
      CALL GRAD_ZCONV(GRAZCO%R,ZCONV%R,MESH2D%XEL%R,MESH2D%YEL%R,
     &                NELEM2,NELMAX2)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
