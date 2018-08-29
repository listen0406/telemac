!               *******************************
                 SUBROUTINE PREBORDERICE_ICE2D
!               *******************************
!
     &(NPOIN,NCBDY,ISBANK,JAMFEM,ISBORDER)
!
!***********************************************************************
! KHIONE                                                          V8P0
!***********************************************************************
!
!brief    
!+
!history  S.E.BOURBAN (HRW)
!+        14/06/2017
!+        V7P3
!+  
!+  
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|                |<--| 
!|                |<--| 
!|                |<--| 
!|                |-->| 
!|                |-->|  
!|                |<--| 
!|                |<--| 
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NPOIN,NCBDY(NPOIN),JAMFEM(NPOIN)
      INTEGER, INTENT(INOUT) :: ISBANK(NPOIN),ISBORDER(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
       DO 20 I = 1, NPOIN
          IF (NCBDY(I).EQ.1) THEN
           ISBANK(I) = 1
          ELSE
           ISBANK(I) = 0
          END IF

          ISBORDER(I) = 0
          IF (JAMFEM(I).EQ.-1) ISBORDER(I) = 1
          IF (JAMFEM(I).EQ.-3) ISBORDER(I) = 3
20     CONTINUE

      RETURN
      END SUBROUTINE PREBORDERICE_ICE2D
