!> @brief PRESCRIBES THE DISCHARGE FOR FLOW IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     ENTET IF YES, LISTING PRINTOUTS ALLOWED
!! @param[in]     I     NUMBER OF THE LIQUID BOUNDARY
!! @param[in]     TIME  TIME OF TIME STEP
      DOUBLE PRECISION FUNCTION Q3
     &( I , TIME , ENTET )
!
      USE INTERFACE_TELEMAC3D, EX_Q3 => Q3
      USE DECLARATIONS_SPECIAL
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC3D
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN) :: I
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
!     THE VALUE IN IT. IF YES, OKQ3 REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKQ3 IS SET  TO .FALSE.
!
      IF(OKQ3(I).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE Q(1), Q(2), ETC, Q(9999), DEPENDING ON I
        FCT='Q(          '
        IF(I.LT.10) THEN
          WRITE(FCT(3:3),FMT='(I1)') I
          FCT(4:4)=')'
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(3:4),FMT='(I2)') I
          FCT(5:5)=')'
        ELSEIF(I.LT.1000) THEN
          WRITE(FCT(3:5),FMT='(I3)') I
          FCT(6:6)=')'
        ELSEIF(I.LT.10000) THEN
          WRITE(FCT(3:6),FMT='(I4)') I
          FCT(7:7)=')'
        ELSE
          WRITE(LU,*) 'Q3 NOT PROGRAMMED FOR MORE THAN 9999 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(Q3,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKQ3(I))
!
      ENDIF
!
      IF(.NOT.OKQ3(I).OR.T3D_FILES(T3DIMP)%NAME(1:1).EQ.' ') THEN
!
!     Q IS TAKEN FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        Q3 = DEBIMP(I)

        ! USER UPDATE
        CALL USER_Q3(Q3, I, TIME, ENTET)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
