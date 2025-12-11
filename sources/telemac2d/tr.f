!> @brief PRESCRIBES THE TRACER VALUES FOR TRACER IMPOSED
!!        LIQUID BOUNDARIES.
!!
!! @param[in]     I     BOUNDARY RANK
!! @param[out]    IERR  IF 0, OK, IF 1: PROBLEM
!! @param[in]     ITRAC TRACER RANK
!! @param[in]     N     GLOBAL NUMBER OF POINT
!!                      IN PARALLEL NUMBER IN THE ORIGINAL MESH
      DOUBLE PRECISION FUNCTION TR
     &( I , ITRAC , N, IERR )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_TR => TR
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: I,N,ITRAC
      INTEGER, INTENT(INOUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=14) FCT
      INTEGER IRANK,NTRACB
!
!-----------------------------------------------------------------------
!
!     A PRIORI ASSUMES THAT TR WILL BE FOUND
!
      IERR=0
!
!     IF LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKTR REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKTR SET     TO .FALSE.
!     RANK OF VALUE IN ARRAY TRACER OR IN LIQUID BOUNDARY FILE
!
      IF(OKTR(I,ITRAC).AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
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
          WRITE(LU,*) 'TR NOT PROGRAMMED FOR MORE THAN 9999 BOUNDARIES'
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
          WRITE(LU,*) 'TR NOT PROGRAMMED FOR MORE THAN 999 TRACERS'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_FRLIQ(TR,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OKTR(I,ITRAC))
!
      ENDIF
!
!     IF VALUE NOT FOUND IN THE LIQUID BOUNDARY FILE
!     OR IF THERE IS NO LIQUID BOUNDARY FILE
!     ATTEMPTS TO FIND IT IN THE STEERING FILE
!
      IF(.NOT.OKTR(I,ITRAC).OR.T2D_FILES(T2DIMP)%NAME(1:1).EQ.' ') THEN
!
        IF(SECCURRENTS) THEN
          NTRACB = NTRAC-1
        ELSE
          NTRACB = NTRAC
        ENDIF
        IRANK=ITRAC+(I-1)*NTRACB
        IF(NTRACE.GE.IRANK) THEN
          TR = TRACER(IRANK)
          OKTR(I,ITRAC)=.TRUE.
        ELSEIF(NTRACE.NE.0) THEN
          WRITE(LU,301) IRANK
301       FORMAT(1X,/,1X,'TR : MORE PRESCRIBED TRACER VALUES'
     &             ,/,1X,'     ARE REQUIRED IN THE PARAMETER FILE'
     &             ,/,1X,'     AT LEAST ',1I6,' MUST BE GIVEN')
          CALL PLANTE(1)
          STOP
!
        ENDIF
!
      ENDIF
!
!     NOTHING FOUND: VALUES WILL BE TAKEN FROM BOUNDARY CONDITION FILE
!
      IF(.NOT.OKTR(I,ITRAC)) THEN
        TR=0.D0
        IERR=1
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
