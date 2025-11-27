!> @brief GIVES THE PRESCRIBED DISCHARGE OF EVERY SOURCE POINT.
!!        VARIATIONS WRT TIME AND SPACE MAY BE IMPLEMENTED.
!!
!! @note T2DVEF IS THE SOURCES FILE IN TELEMAC-2D
!!
!! @param[in]     DISCE ARRAY OF DISCHARGES OF SOURCES
!!                      READ IN THE PARAMETER FILE
!!                      NAME OF DISCE IS DSCE IN TELEMAC-2D
!! @param[in]     I     NUMBER OF THE SOURCE OR OF THE SOURCE REGION
!! @param[in]     TIME  TIME
      DOUBLE PRECISION FUNCTION DEBSCE
     &( TIME , I , DISCE )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY: AT,ENTET,DT,
     &                                  T2D_FILES,T2DVEF,OKDEBSCE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: TIME,DISCE(*)
      INTEGER         , INTENT(IN) :: I
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=14) FCT
      DOUBLE PRECISION DEBSCE1,DEBSCE2
!
!     IF SOURCES FILE EXISTING, ATTEMPT TO FIND
!     THE VALUE IN IT. IF YES, OKDEBSCE REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKDEBSCE SET     TO .FALSE.
!
      IF(OKDEBSCE(I).AND.T2D_FILES(T2DVEF)%NAME(1:1).NE.' ') THEN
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
          WRITE(LU,*) 'DEBSCE NOT PROGRAMMED FOR MORE THAN 9999 SOURCES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_SOURCES(DEBSCE1,FCT,AT-DT,T2D_FILES(T2DVEF)%LU,
     &                        ENTET,OKDEBSCE(I))
        CALL READ_FIC_SOURCES(DEBSCE2,FCT,AT   ,T2D_FILES(T2DVEF)%LU,
     &                        ENTET,OKDEBSCE(I))
        DEBSCE=(DEBSCE1+DEBSCE2)*0.5D0
!
      ENDIF
!
!     BEWARE, AN ERROR IN THE SOURCES FILE MAY REMAIN UNNOTICED
!     BECAUSE WE RESORT HERE TO THE PARAMETER FILE
!
      IF(.NOT.OKDEBSCE(I).OR.T2D_FILES(T2DVEF)%NAME(1:1).EQ.' ') THEN
!
!       DISCE IS TAKEN IN THE PARAMETER FILE
!
!       GLOBAL NUMBER OF SOURCE I IS ISCE(I) IN TELEMAC-2D
        DEBSCE = DISCE(I)
!
      ENDIF
!
      ! USER UPDATE OF VALUE
      CALL USER_DEBSCE(TIME,I,DISCE,DEBSCE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
