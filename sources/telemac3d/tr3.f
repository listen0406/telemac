!> @brief PRESCRIBES THE TRACER  FOR TRACER IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     ENTET LOGICAL, IF YES INFORMATION IS PRINTED
!! @param[in]     I     LIQUID BOUNDARY NUMBER
!! @param[in]     ITRAC TRACER NUMBER
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER OF POINT IN ORIGINAL MESH
!! @param[in]     TIME  TIME OF TIME STEP
      DOUBLE PRECISION FUNCTION TR3
     &( I , ITRAC , N , TIME , ENTET )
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
      INTEGER, INTENT(IN)          :: I,ITRAC,N
      DOUBLE PRECISION, INTENT(IN) :: TIME
      LOGICAL, INTENT(IN)          :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=12) :: FCT
      INTEGER IRANK
!
!-----------------------------------------------------------------------
!
!     RANK OF VALUE IN ARRAY TRACER OR IN LIQUID BOUNDARY FILE
!
      IF(OKTR3(I,ITRAC).AND.T3D_FILES(T3DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE TR(I,ITRAC)
        FCT='TR(         '
        IRANK=4
        IF(I.LT.10) THEN
          WRITE(FCT(IRANK:IRANK),FMT='(I1)') I
          IRANK=IRANK+1
          FCT(IRANK:IRANK)=','
        ELSEIF(I.LT.100) THEN
          WRITE(FCT(IRANK:IRANK+1),FMT='(I2)') I
          IRANK=IRANK+2
          FCT(IRANK:IRANK)=','
        ELSEIF(I.LT.1000) THEN
          WRITE(FCT(IRANK:IRANK+2),FMT='(I3)') I
          IRANK=IRANK+3
          FCT(IRANK:IRANK)=','
        ELSEIF(I.LT.10000) THEN
          WRITE(FCT(IRANK:IRANK+3),FMT='(I4)') I
          IRANK=IRANK+4
          FCT(IRANK:IRANK)=','
        ELSE
          WRITE(LU,*) 'TR3 NOT PROGRAMMED FOR MORE THAN 9999 BOUNDARIES'
          CALL PLANTE(1)
          STOP
        ENDIF
        IRANK=IRANK+1
        IF(ITRAC.LT.10) THEN
          WRITE(FCT(IRANK:IRANK),FMT='(I1)') ITRAC
          IRANK=IRANK+1
          FCT(IRANK:IRANK)=')'
        ELSEIF(ITRAC.LT.100) THEN
          WRITE(FCT(IRANK:IRANK+1),FMT='(I2)') ITRAC
          IRANK=IRANK+2
          FCT(IRANK:IRANK)=')'
        ELSEIF(ITRAC.LT.1000) THEN
          WRITE(FCT(IRANK:IRANK+2),FMT='(I3)') ITRAC
          IRANK=IRANK+3
          FCT(IRANK:IRANK)=')'
        ELSE ! Probably unused because ntrac<maxtrac
          WRITE(LU,*) 'TR3 NOT PROGRAMMED FOR MORE THAN 999 TRACERS'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(TR3,FCT,TIME,T3D_FILES(T3DIMP)%LU,
     &                      ENTET,OKTR3(I,ITRAC))
!
      ENDIF
!
      IF(.NOT.OKTR3(I,ITRAC).OR.T3D_FILES(T3DIMP)%NAME(1:1).EQ.' ') THEN
!
!       TRACER IS TAKEN FROM THE STEERING FILE, BUT MAY BE CHANGED
!       (FIRST THE NTRAC VALUES OF LIQUID BOUNDARY 1, ETC.)
!
        IRANK=ITRAC+(I-1)*NTRAC
        TR3 = TRACER(IRANK)
!
        ! USER UPDATE
        CALL USER_TR3( TR3, I , ITRAC , N , TIME , ENTET )
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
