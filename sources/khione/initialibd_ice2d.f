!               ***************************
                SUBROUTINE INITIALIBD_ICE2D
!               ***************************
     &(U,V,H,NPOIN)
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
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| H          |<--| 
!| NPOIN      |<--| 
!| U          |<--| 
!| V          |<--| 
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_RICE2D,ONLY:XFEM,YFEM,MSBD,KPBD,KPBD1,NPBD,
     &                             ANB,QIB,XBFLX,YBFLX,ANFLX,VWXFLX,
     &                             SLPB,TR,ISEED,ICEDYNAMICS,
     &                             VWYFLX,ITBDF,IQBJB
     
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,          INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(IN) :: U(NPOIN),V(NPOIN),H(NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(.NOT.ICEDYNAMICS) RETURN
!
      CALL SETICEBDFLX_ICE2D(XFEM%R,YFEM%R,MSBD,KPBD,KPBD1,NPBD,
     &                       ANB,QIB,XBFLX,YBFLX,ANFLX,VWXFLX,VWYFLX,
     &                       ITBDF,U,V,H,IQBJB,SLPB,NPOIN,TR)
!
      CALL SETTR_ICE2D(TR,VWXFLX,VWYFLX,SLPB,ITBDF,IQBJB,ANFLX,ISEED)
!
      WRITE(*,*) 'BACK FROM INITIALIBD_ICE2D'
!
      RETURN
      END SUBROUTINE INITIALIBD_ICE2D
