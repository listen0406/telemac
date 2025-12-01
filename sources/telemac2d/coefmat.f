!> @brief ESTABLISHES THE COEFFICIENT MATRICE USED FOR SPECTRUM
!!        ANALYSIS. THE THEORY EMPLOYED HERE IS THE LEAST MEAN
!!        SQUARE ERROR METHOD.
!!
!! @par Reference
!! "SIMULATION DES COURANTS DE MAREE EN MANCHE ET PROCHE ATLANTIQUE",
!! EDF REPORT, J. M. JANIN ET. AL., PP 27-28.
!!
!! @param[in]     PERIAF  PERIOD OF WAVES
!! @param[in]     DT      TIME INTERVAL
!! @param[in]     M       NUMBER OF SAMPLING POINTS
!! @param[in,out] AM      (2NPERIAF*2NPERIAF) COEFFICIENT MATRIX,
!! @param[in]     NPERIAF NUMBER OF WAVES
      SUBROUTINE COEFMAT
     &(PERIAF,DT,M,AM,NPERIAF)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN   ) :: NPERIAF,M
      DOUBLE PRECISION, INTENT(IN   ) :: DT,PERIAF(NPERIAF)
      DOUBLE PRECISION, INTENT(INOUT) :: AM(2*NPERIAF,2*NPERIAF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!                        500>NPERIAF
      DOUBLE PRECISION W(500),PI
      DOUBLE PRECISION A,B,C,D,AA,BB
      INTEGER I,J
!
      INTRINSIC COS,SIN
!
!-----------------------------------------------------------------------
!
      PI = 4.D0 * ATAN( 1.D0 )
!
      DO I = 1, NPERIAF
        W(I)=2.D0*PI/PERIAF(I)
      ENDDO
!
      DO I = 1, NPERIAF
        DO J = 1, NPERIAF
          AA = (W(I)+W(J))*DT
          BB = (W(I)-W(J))*DT
          A = (-1.D0+COS(AA)+COS(M*AA)-COS((M+1)*AA))/(2-2*COS(AA))
          C = (SIN(AA)+SIN(M*AA)-SIN((M+1)*AA))/(2-2*COS(AA))
          IF(I.EQ.J) THEN
            B = M*1.D0
            D = 0.D0
          ELSE
            B = (-1+COS(BB)+COS(M*BB)-COS((M+1)*BB))/(2-2*COS(BB))
            D = (SIN(BB)+SIN(M*BB)-SIN((M+1)*BB))/(2-2*COS(BB))
          ENDIF
          AM(I,J) = (A+B)/(2*M)
          AM(I,NPERIAF+J) = (C-D)/(2*M)
          AM(I+NPERIAF,J) = (C+D)/(2*M)
          AM(I+NPERIAF,NPERIAF+J) = (B-A)/(2*M)
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
