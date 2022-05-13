!                   ******************
                    SUBROUTINE TETPEAK
!                   ******************
!
     &( TETAM , F     , NDIRE , NF    , NPOIN2)
!
!***********************************************************************
! TOMAWAC   V6P1                                   28/06/2011
!***********************************************************************
!
!brief    COMPUTES THE MEAN DIRECTION AT THE FREQUENCY OF THE SPECTRAL PEAK
!+               (BY COMPUTING THE ARC TANGENT OF THE MEAN SINE AND
!+                COSINE). THE RESULT IS IN RADIANS.
!
!history  WA BREUGEM (IMDC)
!+        29/04/2022
!+        V1P0
!+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| COSMOY         |<->| WORK TABLE
!| COSTET         |-->| COSINE OF TETA ANGLE
!| DFREQ          |-->| FREQUENCY STEPS BETWEEN DISCRETIZED FREQUENCIES
!| F              |-->| VARIANCE DENSITY DIRECTIONAL SPECTRUM
!| FREQ           |-->| DISCRETIZED FREQUENCIES
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| SINMOY         |<->| WORK TABLE
!| SINTET         |-->| SINE OF TETA ANGLE
!| TAILF          |-->| FACTEUR DE QUEUE DU SPECTRE
!| TAUXC          |<->| WORK TABLE
!| TAUXS          |<->| WORK TABLE
!| TETAM          |<--| DIRECTIONAL SPECTRUM MEAN DIRECTION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, FREQ, DFREQ, TAILF,
     &                                 COSTET, SINTET
!
      USE INTERFACE_TOMAWAC, EX_TETMOY => TETMOY
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    ::  NF    , NDIRE , NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: TETAM(NPOIN2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IP    , JP    , JF, JPEAK
      DOUBLE PRECISION AUXC  , AUXS  ,SEUIL , COEFT, DFDTET, E,EMAX
      DOUBLE PRECISION DTETAR, COSMOY,SINMOY, TAUXC, TAUXS
!
!-----------------------------------------------------------------------
!
      DTETAR=DEUPI/DBLE(NDIRE)
      SEUIL =1.D-10

!
!.....FIND THE PEAK FREQUENCY
!     """""""""""""""""""""""""""""""""""""""""""""

      DO IP = 1,NPOIN2
        !negative value, to make sure there is always a peak frequency
        EMAX = -1.0d0
        COSMOY=0.D0
        SINMOY=0.D0

        DO JF = 1,NF
!
!.......INTEGRATES WRT DIRECTIONS TO GET E(F)
!       """""""""""""""""""""""""""""""""""""""""""""""""
          E = 0.D0
          DO JP = 1, NDIRE
            E = E + F(IP,JP,JF)
          ENDDO                ! JP
!
!.......KEEPS THE MAXIMUM VALUE FOR E(F) AND ASSOCIATED FREQUENCY
!       """""""""""""""""""""""""""""""""""""""""""""""""""""
          IF (E.GT.EMAX) THEN
            EMAX = E
            JPEAK = JF
          ENDIF
        ENDDO                   ! JF
!
!-----C-------------------------------------------------------C
!-----C  SUMS UP THE DISCRETISED PART OF THE SPECTRUM         C
!-----C-------------------------------------------------------C
!

        DO JP=1,NDIRE
          AUXC=COSTET(JP)*DTETAR
          AUXS=SINTET(JP)*DTETAR
          COSMOY=COSMOY+F(IP,JP,JPEAK)*AUXC
          SINMOY=SINMOY+F(IP,JP,JPEAK)*AUXS
        ENDDO
!Note that no high frequency peak is needed

!-----C-------------------------------------------------------------C
!-----C  COMPUTES THE MEAN DIRECTION                                C
!-----C  (IN RADIANS BETWEEN 0 AND 2.PI)                            C
!-----C-------------------------------------------------------------C
!
        IF(ABS(SINMOY).LT.SEUIL.AND.
     &       ABS(COSMOY).LT.SEUIL) THEN
          TETAM(IP) = 0.D0
        ELSE
          TETAM(IP)=ATAN2(SINMOY,COSMOY)
          IF(TETAM(IP).LT.0.D0) TETAM(IP)=TETAM(IP)+DEUPI
        ENDIF
      ENDDO                     ! IP


!
!-----------------------------------------------------------------------
!
      RETURN
      END
