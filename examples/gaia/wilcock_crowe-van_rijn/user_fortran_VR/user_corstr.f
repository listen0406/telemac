!                   **********************
                    SUBROUTINE USER_CORSTR
!                   **********************
!
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    USER CORRECTS THE FRICTION COEFFICIENT ON THE BOTTOM
!+                WHEN IT IS VARIABLE IN TIME.
!
!history  J-M HERVOUET (LNHE)
!+        17/08/1994
!+        V5P6
!+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!     !2D: EXAMPLE FOR TELEMAC-2D
!     !3D: EXAMPLE FOR TELEMAC-3D
!
!2D   USE DECLARATIONS_TELEMAC2D
!3D   USE DECLARATIONS_TELEMAC3D
!
      USE DECLARATIONS_SPECIAL
! JD
!      USE DECLARATIONS_TELEMAC2D, ONLY : NPOIN,T2D_FILES,T2DGEO,AT,CHESTR
      USE DECLARATIONS_TELEMAC2D
      USE DECLARATIONS_GAIA,      ONLY : ACLADM
! JD END
      IMPLICIT NONE

! JD
!      DOUBLE PRECISION, INTENT(IN)    :: AT
!      TYPE(BIEF_OBJ),   INTENT(IN)    :: CHESTR
      INTEGER                       :: I
!      DOUBLE PRECISION              :: DIAMETER(NPOIN)
!      LOGICAL                       :: OK
! JD END
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
!2D   DO I = 1 , NPOIN
!2D     IF(AT.GT.1200.D0) THEN
!2D       CHESTR%R(I) = 40.D0
!2D     ELSE
!2D       CHESTR%R(I) = 60.D0
!2D     ENDIF
!2D   ENDDO

!JD
      DO I = 1 , NPOIN
	     CHESTR%R(I) = 2.0*ACLADM%R(I)
!        IF(AT.EQ.0.D0) THEN
!          CALL READ_BIN_2D(DIAMETER,'GSD             ',0.D0,
!     &      T2D_FILES(T2DGEO)%LU,
!     &      'SERAFIN ',NPOIN,OK,0.D0)
!          CHESTR%R(I) = DIAMETER(I)
!        ELSE
!          CHESTR%R(I) = 2.0*ACLADM%R(I)
!        ENDIF
      ENDDO
!JD END
!
!-----------------------------------------------------------------------
!
!3D   DO I = 1 , NPOIN2
!3D     IF(AT.GT.1200.D0) THEN
!3D       RUGOF%R(I) = 40.D0
!3D     ELSE
!3D       RUGOF%R(I) = 60.D0
!3D     ENDIF
!3D   ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
