!> @brief PRESCRIBES THE DISCHARGE FOR EVERY SOURCE POINT
!!        (CAN BE A FUNCTION OF TIME AND SPACE/DEPTH).
!!
!! @note NOMVEF AND NVEF ARE THE NAME AND LOGICAL UNIT OF THE SOURCE
!!       FILE IN TELEMAC-2D AND 3D.
!!
!! @param[in]     DISCE ARRAY OF DISCHARGES OF SOURCES
!!                      READ IN THE PARAMETER FILE.
!!                      NAME OF DISCE IS QSCE IN TELEMAC-3D.
!! @param[in]     I     NUMBER OF THE SOURCE
!! @param[in]     TIME  TIME
      DOUBLE PRECISION FUNCTION T3D_DEBSCE
     &( TIME , I , DISCE )
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC3D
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
      CHARACTER(LEN=12) FCT
!
!-----------------------------------------------------------------------
!
!     IF SOURCE FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OK REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OK IS SET  TO .FALSE.
!
      IF(OKDEBSCE(I).AND.T3D_FILES(T3DVEF)%NAME(1:1).NE.' ') THEN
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
          WRITE(LU,*) 'T3D_DEBSCE NOT PROGRAMMED'
          WRITE(LU,*) 'FOR MORE THAN 9999 SOURCES'
          CALL PLANTE(1)
          STOP
        ENDIF
        CALL READ_FIC_SOURCES(T3D_DEBSCE,FCT,AT,T3D_FILES(T3DVEF)%LU,
     &                        INFOGR,OKDEBSCE(I))
!
      ENDIF
!
!     BEWARE: AN ERROR IN THE SOURCE FILE MAY REMAIN UNNOTICED
!     BECAUSE RESORTS HERE TO THE STEERING FILE
!
      IF(.NOT.OKDEBSCE(I).OR.T3D_FILES(T3DVEF)%NAME(1:1).EQ.' ') THEN
!
!       DISCE IS TAKEN FROM THE STEERING FILE
!
!       GLOBAL NUMBER OF SOURCE I IS ISCE(I) IN TELEMAC-3D
        T3D_DEBSCE = DISCE(I)
!
      ENDIF
!
      CALL USER_T3D_DEBSCE(T3D_DEBSCE,TIME,I,DISCE)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
