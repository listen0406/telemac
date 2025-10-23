!> @brief COMPUTES THE MEAN DIRECTIONAL SPREAD (=DIRECTIONAL
!!        WIDTH) S IN DEGREES.
!!
!! @param[in,out] DIRSPR MEAN DIRECTIONAL SPREAD
!! @param[in]     F      VARIANCE DENSITY DIRECTIONAL SPECTRUM
!! @param[in]     NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NF     NUMBER OF FREQUENCIES
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
      SUBROUTINE DIR_SPREAD
     &( DIRSPR, F, NDIRE , NF, NPOIN2)
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,RADDEG, FREQ, DFREQ, TAILF,
     &                                 COSTET, SINTET
!
      USE INTERFACE_TOMAWAC, EX_DIR_SPREAD => DIR_SPREAD
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      INTEGER, INTENT(IN)    :: NF    , NDIRE , NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: DIRSPR(NPOIN2)
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  IP    , JP    , JF
      DOUBLE PRECISION AUXC  , AUXS  , DFDTET, DTETAR, AUXI
      DOUBLE PRECISION SEUIL , COEFT
      DOUBLE PRECISION SINMOY, COSMOY
      DOUBLE PRECISION VARIAN, TAUXE
      DOUBLE PRECISION TAUXS, TAUXC
!
!
      SEUIL=1.D-20
      DTETAR=DEUPI/DBLE(NDIRE)
!
      DO IP=1,NPOIN2
        COSMOY=0.D0
        SINMOY=0.D0
        VARIAN=0.D0
!-----C-------------------------------------------------------C
!-----C  SUMS UP THE DISCRETISED PART OF THE SPECTRUM         C
!-----C-------------------------------------------------------C
        DO JF=1,NF
!
          TAUXC=0.D0
          TAUXS=0.D0
          TAUXE=0.D0
          DFDTET=DFREQ(JF)*DTETAR
          DO JP=1,NDIRE
            AUXC=COSTET(JP)*DFDTET
            AUXS=SINTET(JP)*DFDTET
            TAUXC=TAUXC+F(IP,JP,JF)*AUXC
            TAUXS=TAUXS+F(IP,JP,JF)*AUXS
            TAUXE=TAUXE+F(IP,JP,JF)*DFDTET
          ENDDO
          COSMOY=COSMOY+TAUXC
          SINMOY=SINMOY+TAUXS
          VARIAN=VARIAN+TAUXE
        ENDDO                    ! JF
!-----C-------------------------------------------------------------C
!-----C  TAKES INTO ACCOUNT THE HIGH FREQUENCY PART (OPTIONAL)      C
!-----C-------------------------------------------------------------C
        IF (TAILF.GT.1.D0) THEN
          COEFT=FREQ(NF)/((TAILF-1.D0)*DFREQ(NF))
          COSMOY=COSMOY+TAUXC*COEFT
          SINMOY=SINMOY+TAUXS*COEFT
          VARIAN=VARIAN+TAUXE*COEFT
        ENDIF
!-----C-------------------------------------------------------------C
!-----C  COMPUTES THE DIRECTIONAL WIDTH                             C
!-----C-------------------------------------------------------------C
        IF (VARIAN.GT.SEUIL) THEN
          AUXS=SINMOY/VARIAN
          AUXC=COSMOY/VARIAN
          AUXI=MIN(SQRT(AUXS*AUXS+AUXC*AUXC),1.D0)
          DIRSPR(IP)=SQRT(2.D0*(1.D0-AUXI))*RADDEG
        ELSE
          DIRSPR(IP)=SEUIL
        ENDIF
      ENDDO ! IP
!
      RETURN
      END
