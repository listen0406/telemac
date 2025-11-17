!> @brief PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL
!!        IMPOSED LIQUID BOUNDARIES.
!!
!! @param[in]     ENTET IF YES, LISTING PRINTOUTS ALLOWED
!! @param[in]     I     NUMBER OF LIQUID BOUNDARY
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!! @param[in]     TIME  TIME OF TIME STEP
      DOUBLE PRECISION FUNCTION SL3
     &( I , TIME , N , ENTET )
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
      CHARACTER(LEN=12) :: FCT
!
!-----------------------------------------------------------------------
!
!     IF LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKSL3 REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKSL3 IS SET  TO .FALSE.
!
      IF(OKSL3(I).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE SL(1), SL(2), ETC, SL(9999), DEPENDING ON I
        FCT='SL(         '
        IF(I.LT.10) THEN
          WRITE(FCT(4:4),FMT='(I1)') I
          FCT(5:5)=')'
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(4:5),FMT='(I2)') I
          FCT(6:6)=')'
        ELSEIF(I.LT.1000) THEN
          WRITE(FCT(4:6),FMT='(I3)') I
          FCT(7:7)=')'
        ELSEIF(I.LT.10000) THEN
          WRITE(FCT(4:7),FMT='(I4)') I
          FCT(8:8)=')'
        ELSE
          WRITE(LU,*) 'SL3 NOT PROGRAMMED FOR MORE THAN 9999 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(SL3,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKSL3(I))
!
      ENDIF
!
      IF(.NOT.OKSL3(I).OR.T3D_FILES(T3DIMP)%NAME(1:1).EQ.' ') THEN
!
!     SL IS TAKEN FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        SL3 = COTIMP(I)
!
        ! USER UPDATE OF VALUE
        CALL USER_SL3(I, TIME, N, ENTET, SL3)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
