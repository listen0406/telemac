!> @brief COMPUTES THE COEFFICIENTS RESULTING FROM THE
!!        DISCRETISATION OF THE DIFFERENTIAL EQUATION GOVERNING
!!        THE CONSOLIDATION OF MUDDY BEDS.
!!
!! @param[in]     S3D_IVIDE  INDEX OF EMPTY SPACES AT MESH POINTS
!! @param[in]     S3D_EPAI   THICKNESS OF MESH ELEMENTS DISCRETISING THE BED
!! @param[in,out] TRA01      WORKING ARRAY
!! @param[in]     S3D_NPFMAX MAXIMUM NUMBER OF HORIZONTAL PLANES THAT
!!                           DISCRETISE MUDDY BOTTOM
!! @param[in]     IMAX       NUMBER OF POINTS AT THE BOTTOM MESH
!! @param[in]     NDEB       INDEX LIMITING THE RANGE OF RESOLUTION
!! @param[in]     S3D_RHOS   SEDIMENT DENSITY
!! @param[in]     GRAV       GRAVITY ACCELERATION
!! @param[in]     S3D_DTC    TIME STEP FOR CONSOLIDATION
!! @param[in]     DSIG1      DERIVATIVE OF THE EFFECTIVE STRESS
!!                           AT THE FIRST POINT OF THE MESH
      SUBROUTINE COEF
     &     (S3D_IVIDE, S3D_EPAI, TRA01 ,
     &      S3D_NPFMAX, IMAX , NDEB  ,
     &      S3D_RHOS, GRAV , S3D_DTC, DSIG1    )
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) ::  S3D_NPFMAX, IMAX,NDEB
!
      DOUBLE PRECISION, INTENT(INOUT) :: TRA01(S3D_NPFMAX,6)
      DOUBLE PRECISION, INTENT(IN) :: S3D_EPAI(S3D_NPFMAX-1)
      DOUBLE PRECISION, INTENT(IN) :: S3D_IVIDE(S3D_NPFMAX)
      DOUBLE PRECISION, INTENT(IN) :: S3D_RHOS, GRAV ,S3D_DTC, DSIG1
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
      DOUBLE PRECISION A , D
!
!=======================================================================
!
!      -----INITIALISES THE COEFFICIENTS-----
!
      DO I=NDEB,IMAX
        TRA01(I,3)=0.D0
        TRA01(I,4)=1.D0
        TRA01(I,5)=0.D0
        TRA01(I,6)=0.D0
      END DO
!
!     -----COMPUTES THE COEFFICIENTS AT THE MESH NODES-----
!
!     ...NODE ON THE BOTTOM:
      TRA01(NDEB,5)=-1.D0
      TRA01(NDEB,6)=(S3D_RHOS-1000.D0)*GRAV*S3D_EPAI(1)/DSIG1
!
!     ...INTERIOR NODE:
      DO I=NDEB+1,IMAX-1
!
        IF (TRA01(I,1).GE.1.D-10) THEN
          A=TRA01(I,1)/(S3D_EPAI(I-1))
          D=1.D0
        ELSE
          A=TRA01(I,1)/(S3D_EPAI(I))
          D=0.D0
        ENDIF
!
        TRA01(I,3)=S3D_DTC*(-(TRA01(I,2)+TRA01(I-1,2))/((S3D_EPAI(I)+
     &             S3D_EPAI(I-1))*S3D_EPAI(I-1))-D*A)
        TRA01(I,5)=S3D_DTC*((1.D0-D)*A-((TRA01(I,2)+TRA01(I+1,2))
     &                /((S3D_EPAI(I)+S3D_EPAI(I-1))*S3D_EPAI(I))))
        TRA01(I,4)=1.D0-TRA01(I,3)-TRA01(I,5)
        TRA01(I,6)=S3D_IVIDE(I)
!
      END DO
!
!     ...INTERFACE NODE:
      TRA01(IMAX,6)=S3D_IVIDE(IMAX)
!
      RETURN
      END SUBROUTINE COEF
