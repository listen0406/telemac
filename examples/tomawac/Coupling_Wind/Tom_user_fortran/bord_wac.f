!> @brief Applies boundary conditions for spectral density
!!        at specific points
!!
!! @param[in,out] F      Spectral density
!! @param[in]     NDIRE  Number of directions
!! @param[in]     NF     Number of frequencies
!! @param[in]     NPOIN2 Number of points in 2D mesh
!! @param[in]     IP     Index of the point where to apply the BC
      SUBROUTINE BORD_WAC
     &(F,NDIRE,NF,NPOIN2,IP)
!
      USE BIEF
      USE DECLARATIONS_TOMAWAC ,ONLY : MESH
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL
!
      IMPLICIT NONE
!
      INTEGER NDIRE,NF,NPOIN2
!
      DOUBLE PRECISION F(NPOIN2,NDIRE,NF)
!
      INTEGER IFF,IPLAN
      INTEGER IP, IMIL, IDRO, IGAU
      DOUBLE PRECISION DUMMY(100,100)
!
!***********************************************************************
!
      IMIL=1117+IP-1
      IF (IMIL.EQ.1156) IMIL=116
      IGAU=180-IP+1
      IDRO= 52+IP-1
!
      IMIL=GLOBAL_TO_LOCAL_POINT(IMIL,MESH)
      IF(IMIL.EQ.0) THEN
        DO IFF=1,NF
          DO IPLAN = 1,NDIRE
            DUMMY(IPLAN,IFF)=0.D0
          ENDDO
        ENDDO
      ELSE
        DO IFF=1,NF
          DO IPLAN = 1,NDIRE
            DUMMY(IPLAN,IFF)=F(IMIL,IPLAN,IFF)
          ENDDO
        ENDDO
      ENDIF
!
      DO IFF=1,NF
        DO IPLAN=1,NDIRE
          DUMMY(IPLAN,IFF) = P_MAX(DUMMY(IPLAN,IFF))
!     &                    + P_MIN(DUMMY(IPLAN,IFF))
        ENDDO
      ENDDO
!
      IGAU=GLOBAL_TO_LOCAL_POINT(IGAU,MESH)
      IDRO=GLOBAL_TO_LOCAL_POINT(IDRO,MESH)
      IF(IGAU.GT.0) THEN
        DO IFF=1,NF
          DO IPLAN = 1,NDIRE
            F(IGAU,IPLAN,IFF) = DUMMY(IPLAN,IFF)
          ENDDO
        ENDDO
      ENDIF
      IF(IDRO.GT.0) THEN
        DO IFF=1,NF
          DO IPLAN = 1,NDIRE
            F(IDRO,IPLAN,IFF) = DUMMY(IPLAN,IFF)
          ENDDO
        ENDDO
      ENDIF
!
      RETURN
      END

