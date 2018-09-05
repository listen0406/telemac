!                    *********************
                     SUBROUTINE INIT_COMPO
!                    *********************
!
     &(NCOUCHES)
!
!***********************************************************************
! SISYPHE   V7P3
!***********************************************************************
!
!brief    INITIAL FRACTION DISTRIBUTION, STRATIFICATION,
!+                VARIATION IN SPACE.
!
!warning  USER SUBROUTINE; MUST BE CODED BY THE USER
!code
!+  EXAMPLE:
!+      NCOUCHES(J) = 10
!+      ES(J,1) = 1.D0
!+      ES(J,2) = 1.D0
!+      ES(J,3) = 1.D0
!+      ES(J,4) = 1.D0
!+      ES(J,5) = 1.D0
!+      ES(J,6) = 1.D0
!+      ES(J,7) = 1.D0
!+      ES(J,8) = 1.D0
!+      ES(J,9) = 1.D0
!+        DO I = 1, NSICLA
!+          DO K = 1, NCOUCHES(J)
!+          AVAIL(J,K,I) = AVA0(I)
!+          ENDDO
!+        ENDDO
!
!history  MATTHIEU GONZALES DE LINARES
!+        2002
!+        V6P0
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
!history  J-M HERVOUET (EDF LAB, LNHE)
!+        2016
!+        V7P2
!+   Checking coherence of data: ZR+sediment height=ZF
!
!history  R.KOPMANN (BAW)
!+        30/01/2018
!+        V7P2
!+   Correct initialisation of all layers and consistency with cas-file by default
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NCOUCHES       |-->| NUMBER OF LAYER FOR EACH POINT
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_SISYPHE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!                                       NPOIN
      INTEGER, INTENT (INOUT)::NCOUCHES(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I , J
!
!-----------------------------------------------------------------------
!
      DO J=1,NPOIN
!
!       BY DEFAULT : UNIFORM BED COMPOSITION
!
        NCOUCHES(J) = 1
!
        IF (ZF%R(J)>454.5D0) THEN
!
          AVAIL(J,1,1) = 0.065
          AVAIL(J,1,2) = 0.045
          AVAIL(J,1,3) = 0.145
          AVAIL(J,1,4) = 0.285
          AVAIL(J,1,5) = 0.345
          AVAIL(J,1,6) = 0.115
!
        ELSEIF(ZF%R(J)<453.8D0) THEN
!
          AVAIL(J,1,1) = 0.065D0
          AVAIL(J,1,2) = 0.
          AVAIL(J,1,3) = 0.
          AVAIL(J,1,4) = 0.
          AVAIL(J,1,5) = 0.
          AVAIL(J,1,6) = 0.935D0
!
        ELSEIF(ZF%R(J)<454.5D0.AND.ZF%R(J)>453.8D0) THEN
!         DGRA = DMAX + (zf%R(J)-453.8D0)*(0.022D0-DMAX)/(454.5D0-453.8D0)
!
          AVAIL(J,1,1) = 0.065
          AVAIL(J,1,2) = 0.045*(ZF%R(J)-453.8D0)/(454.5D0-453.8D0)
          AVAIL(J,1,3) = 0.145*(ZF%R(J)-453.8D0)/(454.5D0-453.8D0)
          AVAIL(J,1,4) = 0.285*(ZF%R(J)-453.8D0)/(454.5D0-453.8D0)
          AVAIL(J,1,5) = 0.345*(ZF%R(J)-453.8D0)/(454.5D0-453.8D0)
          AVAIL(J,1,6) = 1.-(AVAIL(J,1,1)+AVAIL(J,1,2)+AVAIL(J,1,3)
     &                        +AVAIL(J,1,4)+AVAIL(J,1,5))
!
        ENDIF
      ENDDO
!  TO BE FILLED BY THE USER
!      NCOUCHES(J) = 10
!      ES(J,1) = 1.D0
!      ES(J,2) = 1.D0
!      ES(J,3) = 1.D0
!      ES(J,4) = 1.D0
!      ES(J,5) = 1.D0
!      ES(J,6) = 1.D0
!      ES(J,7) = 1.D0
!      ES(J,8) = 1.D0
!      ES(J,9) = 1.D0
!        DO I = 1, NSICLA
!          DO K = 1, NCOUCHES(J)
!          AVAIL(J,K,I) = AVA0(I)
!       ENDDO
!        ENDDO
!
!
      RETURN
      END

