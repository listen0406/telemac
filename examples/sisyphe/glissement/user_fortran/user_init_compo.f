!                    **************************
                     SUBROUTINE USER_INIT_COMPO
!                    **************************
!
     &(NCOUCHES)
!
!***********************************************************************
! SISYPHE
!***********************************************************************
!
!brief    USER INITIAL FRACTION DISTRIBUTION, STRATIFICATION,
!+                VARIATION IN SPACE.
!
!history  MATTHIEU GONZALES DE LINARES
!+        2002
!+        V6P0
!+
!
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
      INTEGER, INTENT (INOUT)::NCOUCHES(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I, J, K
      DOUBLE PRECISION HEIGHT
!
!-----------------------------------------------------------------------
!
      DO J=1,NPOIN
!
        NCOUCHES(J) = NOMBLAY
        DO K=1,NOMBLAY
          DO I = 1, NSICLA
            AVAIL(J,K,I) = AVA0(I)
          ENDDO
        END DO

        AVAIL(J,1,1)=       0.2D0*MESH%X%R(J) /16.D0
        AVAIL(J,1,2)=       0.6D0*MESH%X%R(J) /16.D0
        AVAIL(J,1,3)=(16.D0-0.8D0*MESH%X%R(J))/16.D0

        ES(J,1) = MIN(ELAY0,ZF%R(J)-ZR%R(J))
        DO K = 2, NOMBLAY
          HEIGHT = (ZF%R(J)-ZR%R(J)-ELAY0)
          IF(HEIGHT.GT.0.D0) THEN
            ES(J,K)=HEIGHT/(NOMBLAY-1)
          ELSE
            ES(J,K) = 0.D0
          ENDIF
        ENDDO

      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
