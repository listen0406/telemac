!                    ********************************
                     SUBROUTINE USER_PRERES_TELEMAC2D
!                    ********************************
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    PREPARES THE USER VARIABLES WHICH WILL BE WRITTEN TO
!+                THE RESULTS FILE OR TO THE LISTING.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_PRERES_TELEMAC2D =>
     &                         USER_PRERES_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMAX,P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CC, HHH
      INTEGER N
!
!=======================================================================
! COMPUTE THE EXACT WATER DEPTH
!=======================================================================
!
      CC=SQRT(4.D0*9.81D0)
      IF((LEO.AND.SORLEO(23)).OR.(IMP.AND.SORIMP(23))) THEN
        DO N=1,NPOIN
          HHH = MAX(0.D0,CC-(X(N)-10.5D0)/2.D0/MAX(AT,DT))
          HHH = 4.D0*HHH**2/9.D0/9.81D0
          PRIVE%ADR(1)%P%R(N) = MIN(4.D0,HHH)
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTE THE EXACT VELOCITY
!=======================================================================
!
      IF((LEO.AND.SORLEO(24)).OR.(IMP.AND.SORIMP(24))) THEN
        DO N=1,NPOIN
          PRIVE%ADR(2)%P%R(N) = 2.D0*(CC+X(N)/MAX(AT,DT))/3.D0
        ENDDO
      ENDIF
!
!=======================================================================
!
      RETURN
      END
