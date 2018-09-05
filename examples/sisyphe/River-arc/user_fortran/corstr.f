!                    *****************
                     SUBROUTINE CORSTR
!                    *****************
!
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    CORRECTS THE FRICTION COEFFICIENT ON THE BOTTOM
!+                WHEN IT IS VARIABLE IN TIME.
!
!warning  USER SUBROUTINE; MUST BE CODED BY THE USER; THIS IS MERELY AN EXAMPLE
!code
!+2D   DO I = 1 , NPOIN
!+2D     IF(AT.GT.1200.D0) THEN
!+2D       CHESTR%R(I) = 40.D0
!+2D     ELSE
!+2D       CHESTR%R(I) = 60.D0
!+2D     ENDIF
!+2D   ENDDO
!
!history  J-M HERVOUET (LNHE)
!+        17/08/1994
!+        V5P6
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
!     C2D: EXAMPLE FOR TELEMAC-2D
!     C3D: EXAMPLE FOR TELEMAC-3D
!
      USE DECLARATIONS_TELEMAC2D
!3D   USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER I
!
      INTEGER NPMAX2,ND,NG
!
      PARAMETER (NPMAX2=200)
      DOUBLE PRECISION XD(NPMAX2),YD(NPMAX2)
      DOUBLE PRECISION XG(NPMAX2),YG(NPMAX2)
!
      DOUBLE PRECISION ZTAMPON,DISTOT,DIST
!
      DOUBLE PRECISION Q,DGRA,DMAX
      EXTERNAL         Q
!
!-----------------------------------------------------------------------
!
!2D   DO I = 1 , NPOIN
!2D     IF(AT.GT.1200.D0) THEN
!2D       CHESTR%R(I) = 40.D0
!2D     ELSE
!2D       CHESTR%R(I) = 60.D0
!2D     ENDIF
!2D   ENDDO
!
!-----------------------------------------------------------------------
!
!3D   DO I = 1 , NPOIN2
!3D     IF(AT.GT.1200.D0) THEN
!3D       RUGOF%R(I) = 40.D0
!3D     ELSE
!3D       RUGOF%R(I) = 60.D0
!3D     ENDIF
!3D   ENDDO
      ND=17
!
      XD(01)=462.665
      YD(01)=1186.187
      XD(02)=449.843
      YD(02)=1184.821
      XD(03)=446.900
      YD(03)=1181.878
      XD(04)=463.611
      YD(04)=1148.455
      XD(05)=480.638
      YD(05)=1118.921
      XD(06)=494.617
      YD(06)=1098.005
      XD(07)=504.181
      YD(07)=1082.765
      XD(08)=511.854
      YD(08)=1070.783
      XD(09)=527.199
      YD(09)=1046.504
      XD(10)=544.331
      YD(10)=1017.811
      XD(11)=548.325
      YD(11)=1011.505
      XD(12)=552.529
      YD(12)=1004.358
      XD(13)=558.625
      YD(13)= 993.847
      XD(14)= 568.715
      YD(14)= 972.091
      XD(15)= 620.952
      YD(15)= 861.942
      XD(16)=627.468
      YD(16)= 869.615
      XD(17)= 652.378
      YD(17)= 934.779
!
      NG=13
!
      XG(01)=400.759
      YG(01)=1162.329
      XG(02)=413.372
      YG(02)=1166.112
      XG(03)=431.134
      YG(03)=1129.116
      XG(04)=481.584
      YG(04)=1031.474
      XG(05)=491.043
      YG(05)=1014.868
      XG(06)=494.407
      YG(06)=1008.667
      XG(07)=518.896
      YG(07)= 966.941
      XG(08)=530.142
      YG(08)= 948.232
      XG(09)=557.574
      YG(09)= 899.884
      XG(10)=567.559
      YG(10)= 880.230
      XG(11)=573.129
      YG(11)= 866.146
      XG(12)=581.538
      YG(12)= 844.915
      XG(13)=568.400
      YG(13)= 840.606
!
!
      DO I = 1 , NPOIN
        IF (INPOLY(MESH%X%R(I),MESH%Y%R(I),XD,YD,ND)) THEN
          CHESTR%R(I) = 1.D0
        ENDIF

        IF (INPOLY(MESH%X%R(I),MESH%Y%R(I),XG,YG,NG)) THEN
          CHESTR%R(I) = 1.D0
        ENDIF

      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
