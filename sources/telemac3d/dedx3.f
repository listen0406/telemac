!                   *****************************
                    DOUBLE PRECISION FUNCTION DEDX3
!                   *****************************
!
     &( I , TIME , N , ENTET )
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    PRESCRIBES THE FREE SURFACE ELEVATION GRADIENT
!+                IMPOSED LIQUID BOUNDARIES.
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ENTET          |-->| IF YES, LISTING PRINTOUTS ALLOWED
!| I              |-->| NUMBER OF LIQUID BOUNDARY
!| N              |-->| GLOBAL NUMBER OF POINT
!|                |   | IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!| TIME           |-->| TIME OF TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN) :: I,N
      DOUBLE PRECISION , INTENT(IN) :: TIME
      LOGICAL          , INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=9) :: FCT
!
!-----------------------------------------------------------------------
!
!     IF LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKDEDX3 REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKDEDX3 IS SET  TO .FALSE.
!
      IF(OKDEDX3(I).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE DEDX3(1), DEDX3(2), ETC, DEDX3(99), DEPENDING ON I
        FCT='DEDX(    '
        IF(I.LT.10) THEN
          WRITE(FCT(6:6),FMT='(I1)') I
          FCT(7:7)=')'
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(6:7),FMT='(I2)') I
          FCT(8:8)=')'
        ELSE
          WRITE(LU,*) 'DEDX3 NOT PROGRAMMED FOR MORE
     &                 THAN 99 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(DEDX3,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKDEDX3(I))
!
      ENDIF
!
      IF(.NOT.OKDEDX3(I).OR.T3D_FILES(T3DIMP)%NAME(1:1).EQ.' ') THEN
!
!     SL IS TAKEN FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        DEDX3 = GRAD_COTIMP(I)
!
        ! USER UPDATE OF VALUE
        CALL USER_DEDX3(I, TIME, N, ENTET, DEDX3)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
