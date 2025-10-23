!> @brief SPARSE MATRIX PACKAGE - NONSYMMETRIC CODES
!!        REORDERS ROWS OF A, LEAVING ROW ORDER UNCHANGED
!!
!! @verbatim
!!       PARAMETERS USED INTERNALLY..
!! NIA     P     - AT THE KTH STEP, P IS A LINKED LIST OF THE REORDERED
!!                   COLUMN INDICES OF THE KTH ROW OF A.  P(N+1) POINTS
!!                   TO THE FIRST ENTRY IN THE LIST.
!!                   SIZE = N+1.
!! NIA     JAR   - AT THE KTH STEP,JAR CONTAINS THE ELEMENTS OF THE
!!                   REORDERED COLUMN INDICES OF A.
!!                   SIZE = N.
!! FIA     AR    - AT THE KTH STEP, AR CONTAINS THE ELEMENTS OF THE
!!                   REORDERED ROW OF A.
!!                   SIZE = N.
!! @endverbatim
!!
!! @note INSPIRED FROM PACKAGE CMLIB3 - YALE UNIVERSITE-YSMP
!!
!! @param[in]     N    RANK OF MATRIX
!! @param[in]     IC   INVERSE OF THE ORDERING OF THE COLUMNS OF MATRIX
!! @param[in]     IA   POINTER TO DELIMIT THE ROWS IN A; SIZE = N+1
!! @param[in]     JA   POINTER TO DELIMIT THE ROWS IN A; SIZE = N+1
!! @param[in]     A    NONZERO ENTRIES OF THE COEFFICIENT MATRIX M,
!!                     STORED BY ROWS
!! @param[in,out] JAR  REORDERED COLUMN INDICES OF A AT THE KTH STEP
!! @param[in,out] AR   REORDERED ROW OF A AT THE KTH STEP
!! @param[in,out] P    LINKED LIST OF THE REORDERED COLUMN INDICES
!!                     OF THE KTH ROW OF A
!! @param[in,out] FLAG INDICATOR ERROR:
!!                     =0. : NO ERROR
!!                     =N+K: DUPLICATE ENTRY IN A
!!                     =N+1: ROWS OF A ARE NOT REORDERED
      SUBROUTINE SD_NROC
     &(N, IC, IA, JA, A, JAR, AR, P, FLAG)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  IC(*), IA(*), JA(*), JAR(*), P(*), FLAG
      INTEGER  K,N,JMAX,J,NEWJ,I,JMIN
      DOUBLE PRECISION  A(*), AR(*)
!
!  ******  FOR EACH NONEMPTY ROW  *******************************
      DO K=1,N
        JMIN = IA(K)
        JMAX = IA(K+1) - 1
        IF(JMIN .GT. JMAX) CYCLE
        P(N+1) = N + 1
!  ******  INSERT EACH ELEMENT IN THE LIST  *********************
        DO J=JMIN,JMAX
          NEWJ = IC(JA(J))
          I = N + 1
          DO
            IF(P(I) .GE. NEWJ) EXIT
            I = P(I)
          ENDDO
          IF(P(I) .EQ. NEWJ) THEN
! ** ERROR.. DUPLICATE ENTRY IN A
            FLAG = N + K
            RETURN
          ENDIF
          P(NEWJ) = P(I)
          P(I) = NEWJ
          JAR(NEWJ) = JA(J)
          AR(NEWJ) = A(J)
        ENDDO ! J
!  ******  REPLACE OLD ROW IN JA AND A  *************************
        I = N + 1
        DO J=JMIN,JMAX
          I = P(I)
          JA(J) = JAR(I)
          A(J) = AR(I)
        ENDDO ! J
      ENDDO ! K
      FLAG = 0
!
      RETURN
!
      END
