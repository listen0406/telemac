!                       **********************
                        SUBROUTINE FLUX_CHOICE
!                       **********************
     &(SCHEME,HG,HD,HRG,HRD,UG,UD,VG,VD,ZG,ZD,
     & XNN,YNN,FLXG,FLXD,G,HG_UP,HD_UP,VG_UP,VD_UP,DT,DX)

      INTEGER, INTENT(IN) :: SCHEME
      DOUBLE PRECISION, INTENT(IN) :: HG,HD,UG,UD,VG,VD,ZG,ZD,HRG,HRD
      DOUBLE PRECISION, INTENT(IN) :: XNN,YNN,G,DT,DX
      DOUBLE PRECISION, INTENT(INOUT) :: FLXG(3),FLXD(3)

      SELECT CASE (SCHEME)
      CASE(0)
        CALL FLUX_ROE(HG,HD,UG,UD,VG,VD,XNN,YNN,G,FLXG)
        FLXD(1) = FLXG(1)
        FLXD(2) = FLXG(2)
        FLXD(3) = FLXG(3)
      CASE(1)
        CALL FLUX_KIN(HRG,HRD,UG,UD,VG,VD,XNN,YNN,G,FLXG)
!        FLXD(1) = FLXG(1)
!        FLXD(2) = FLXG(2)
!        FLXD(3) = FLXG(3)
      CASE(2)
        CALL FLU_ZOKAGOA(HG,HD,ZG,ZD,UG,UD,VG,VD,XNN,YNN,FLXG,FLXD,G)
      CASE(3)
        CALL FLU_TCHAMEN(HG,HD,ZG,ZD,UG,UD,VG,VD,XNN,YNN,FLXG,FLXD,G)
      CASE(4)
        CALL FLUX_HLLC(HRG,HRD,UG,UD,VG,VD,XNN,YNN,FLXG,.TRUE.)
        FLXD(1) = FLXG(1)
        FLXD(2) = FLXG(2)
        FLXD(3) = FLXG(3)
      CASE(5)
        CALL FLUX_WAF(HRG,HRD,UG,UD,VG,VD,HG_UP,HD_UP,VG_UP,VD_UP,
     &                XNN,YNN,DT,DX,FLXG)
        FLXD(1) = FLXG(1)
        FLXD(2) = FLXG(2)
        FLXD(3) = FLXG(3)
      END SELECT
!
      RETURN
      END
