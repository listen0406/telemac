!                   *******************************
                    SUBROUTINE USER_UTIMP_TELEMAC2D
!                   *******************************
!
     &(LTL,ATL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    WRITES OUT ADDITIONAL OUTPUT REQUIRED BY THE USER.
!
!note     THIS SUBROUTINE IS CALLED IN THE SAME PLACES AS THE
!+                MAIN TELEMAC2D OUTPUT SUBROUTINE (NAMED DESIMP),
!+                I.E. CALLED TWICE:
!+
!note   (1) ONCE PER RUN, WHEN LTL==0, INDEPENDENTLY OF WHETHER
!+             'OUTPUT OF INITIAL CONDITIONS : YES' IS SET OR NOT
!note   (2) EACH TIME STEP JUST AFTER DESIMP-OUTPUT
!
!history  JACEK A. JANKOWSKI PINXIT, BAW KARLSRUHE, JACEK.JANKOWSKI@BAW.DE
!+        **/08/2003
!+        V5P4
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ATL            |-->| TIME OF TIME STEP, IN SECONDS
!| GRADEBL        |-->| FIRST TIME STEP FOR GRAPHIC OUTPUTS
!| GRAPRDL        |-->| PERIOD OF GRAPHIC OUTPUTS
!| LISDEBL        |-->| FIRST TIME STEP FOR LISTING OUTPUTS
!| LISPRDL        |-->| PERIOD OF LISTING OUTPUTS
!| LTL            |-->| CURRENT TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      use declarations_gaia, only : evcl_mb
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: ATL
      INTEGER, INTENT(IN) :: LTL,GRADEBL,GRAPRDL,LISDEBL,LISPRDL
      INTEGER :: I
      DOUBLE PRECISION :: MASSBOX,LAST_MASSBOX,MASSGES,MASSBOXSUSP
      DOUBLE PRECISION :: MASSBOXGAI,LAST_MASSBOXGAI,MASSGESGAI
      DOUBLE PRECISION :: LAST_MASSBOXSUSP,MASSBOXSUSPGES
      SAVE :: LAST_MASSBOX,LAST_MASSBOXGAI,LAST_MASSBOXSUSP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!
!-----------------------------------------------------------------------
!
!     calculating massbox between fluxline 3 and 4 (y>=101)
      MASSBOX = 0.D0
      MASSGES = 0.D0
      MASSBOXGAI = 0.D0
      MASSGESGAI = 0.D0
      MASSBOXSUSP = 0.D0
      MASSBOXSUSPGES = 0.D0
      DO I = 1,NPOIN
!     print*,'mesh',mesh%y%r(i)
         MASSGES = MASSGES + H%R(I)*VOLU2D%R(I)
        IF(NTRAC.GE.1)MASSBOXSUSPGES = MASSBOXSUSPGES +
     &    T%ADR(1)%P%R(I)*H%R(I)* VOLU2D%R(I)
!     MASSGESGAI = MASSGESGAI + ZF%R(I)*VOLU2D%R(I)
         IF(LT.GT.1)
     &   MASSGESGAI = MASSGESGAI + EVCL_MB%ADR(1)%P%R(I)*VOLU2D%R(I)         
         IF(MESH%Y%R(I).GE.42.5D0) THEN
!            print*,'mass',h%r(i),zf%r(i),volu2d%r(i)
            MASSBOX = MASSBOX + H%R(I)*VOLU2D%R(I)
            IF(NTRAC.GE.1)MASSBOXSUSP = MASSBOXSUSP +
     &       T%ADR(1)%P%R(I)*H%R(I)*VOLU2D%R(I)
! mit ZF ist es irgendwie nicht gut...            
!     MASSBOXGAI = MASSBOXGAI + ZF%R(I)*VOLU2D%R(I)
         IF(LT.GT.1)            
     &     MASSBOXGAI = MASSBOXGAI + EVCL_MB%ADR(1)%P%R(I)*VOLU2D%R(I)  
         ENDIF
      END DO
      IF(LISPRDL*(LTL/LISPRDL).EQ.LTL.AND.LT.GT.0) THEN
      print*,'MASSBOX',MASSBOX,MASSBOX-LAST_MASSBOX,MASSGES
      print*,'MASSBOGAI',MASSBOXGAI,MASSBOXGAI-LAST_MASSBOXGAI,
     &     MASSGESGAI
      print*,'MASSSUSP',MASSBOXSUSP,MASSBOXSUSP-LAST_MASSBOXSUSP
      ENDIF

      LAST_MASSBOX = MASSBOX
      LAST_MASSBOXGAI = MASSBOXGAI
      LAST_MASSBOXSUSP = MASSBOXSUSP

      IF(LT.EQ.1) print*,'FLODEL',YAFLODEL

      
      RETURN
      END SUBROUTINE
