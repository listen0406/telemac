!> @brief PRESCRIBES THE VELOCITY FOR VEL IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     ENTET LOGICAL, IF YES INFORMATION IS PRINTED
!! @param[in]     I     NUMBER OF LIQUID BOUNDARY
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!! @param[in]     TIME  TIME OF TIME STEP
      DOUBLE PRECISION FUNCTION VIT3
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
!     THE VALUE IN IT. IF YES, OK REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OK IS SET  TO .FALSE.
!
      IF(OKVIT3(I).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE VIT(1), VIT(2), ETC, VIT(99), DEPENDING ON I
        FCT='VIT(        '
        IF(I.LT.10) THEN
          WRITE(FCT(5:5),FMT='(I1)') I
          FCT(6:6)=')'
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(5:6),FMT='(I2)') I
          FCT(7:7)=')'
        ELSE
          WRITE(LU,*) 'VIT3 NOT PROGRAMMED FOR MORE
     &                               THAN 99 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(VIT3,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKVIT3(I))
!
      ENDIF
!
      IF(.NOT.OKVIT3(I).OR.T3D_FILES(T3DIMP)%NAME(1:1).EQ.' ') THEN
!
!     SL IS TAKEN FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        VIT3 = VITIMP(I)

        ! USER UPDATE
        CALL USER_VIT3(VIT3, I, TIME, N, ENTET)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
