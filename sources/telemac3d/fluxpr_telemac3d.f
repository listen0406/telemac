!> @brief COMPUTES FLUXES THROUGH CONTROL SECTIONS
!!        AND SUMS THESE UP TO EVALUATE OSCILLATING VOLUMES.
!!
!! @note PRINTOUTS OF DISCHARGES THROUGH CONTROL SECTIONS ARE DONE
!!       IN THIS ROUTINE. YOU CAN REWRITE IT TO DIVERT THESE
!!       PRINTOUTS TO A FILE OR TO CHANGE THE FORMAT
!!
!! @param[in]     NSEC   NUMBER OF CONTROL SECTIONS
!! @param[in]     CTRLSC NUMBERS OF POINTS IN THE CONTROL SECTIONS
!! @param[in]     FLX    FLUXES THROUGH CONTROL SECTIONS
!! @param[in]     VOLNEG CUMULATED NEGATIVE VOLUME THROUGH SECTIONS
!! @param[in]     VOLPOS CUMULATED POSITIVE VOLUME THROUGH SECTIONS
!! @param[in]     INFO   IF YES : INFORMATION IS PRINTED
!! @param[in]     TPS    TIME IN SECONDS
!! @param[in]     NSEG   NUMBER OF SEGMENTS
!! @param[in]     NCSIZE NUMBER OF PROCESSORS
!! @param[in]     CUMFLO KEYWORD: PRINTING CUMULATED FLOWRATES
      SUBROUTINE FLUXPR_TELEMAC3D
     &(NSEC,CTRLSC,FLX,VOLNEG,VOLPOS,INFO,TPS,NSEG,NCSIZE,CUMFLO)
!
      USE BIEF_DEF, ONLY: IPID
      USE DECLARATIONS_TELEMAC3D, ONLY: T3D_FILES,T3DSEO,CHAIN,TITCAS,
     &                                  WORK_FPR,INIT_FPR,NSEO_FPR
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NSEC,NCSIZE
      INTEGER, INTENT(IN)          :: CTRLSC(*)
      INTEGER, INTENT(IN)          :: NSEG(NSEC)
      LOGICAL, INTENT(IN)          :: INFO,CUMFLO
      DOUBLE PRECISION, INTENT(IN) :: FLX(NSEC)
      DOUBLE PRECISION, INTENT(IN) :: VOLNEG(NSEC),VOLPOS(NSEC)
      DOUBLE PRECISION, INTENT(IN) :: TPS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
      INTEGER ISEC,ERR
      CHARACTER(LEN=16), PARAMETER :: FMTZON='(4(1X,1PG21.14))'
      DOUBLE PRECISION :: DTMP1,DTMP2,DTMP3
!
!-----------------------------------------------------------------------
!
      IF(INFO) THEN
!
!-----------------------------------------------------------------------
! CHAIN ALLOCATED, I.E. SERIAL OR PARALLEL CASE FROM SECTIONS INPUT FILE
!       WE CAN APPLY CO-ORDINATES INSTEAD AND/OR NAMES OF SECTIONS
!
        IF(NCSIZE.LE.1) THEN ! SERIAL
          DO ISEC = 1,NSEC
            IF(CUMFLO) THEN
              WRITE(LU,231) ISEC,TRIM(CHAIN(ISEC)%DESCR),
     &                      FLX(ISEC),VOLNEG(ISEC),VOLPOS(ISEC)
            ELSE
              WRITE(LU,237) ISEC,TRIM(CHAIN(ISEC)%DESCR),
     &                      FLX(ISEC)
            ENDIF
231   FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (NAME ',A,')',//,5X,
     &               'DISCHARGE: '                 ,G16.7,/,5X,
     &               'NEGATIVE VOLUME THROUGH THE SECTION: ',G16.7,/,5X,
     &               'POSITIVE VOLUME THROUGH THE SECTION: ',G16.7)
237   FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (NAME ',A,')',//,5X,
     &               'DISCHARGE: '                 ,G16.7)
          ENDDO
!
        ELSE
!
          DO ISEC = 1,NSEC
!
            DTMP1 = P_SUM(FLX(ISEC))
            DTMP2 = P_SUM(VOLNEG(ISEC))
            DTMP3 = P_SUM(VOLPOS(ISEC))
!
            WRITE(LU,233) ISEC,TRIM(CHAIN(ISEC)%DESCR),
     &                    DTMP1,DTMP2,DTMP3
233         FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (NAME ',A,')',//,5X,
     &               'DISCHARGE: '                 ,G16.7,/,5X,
     &               'NEGATIVE VOLUME THROUGH THE SECTION: ',G16.7,/,5X,
     &               'POSITIVE VOLUME THROUGH THE SECTION: ',G16.7)
!
          ENDDO
        ENDIF
!
      ENDIF
!
!-----------------------------------------------------------------------
! MASTER WRITES A NICE SECTIONS OUTPUT FILE, THE HEADER ONLY ONCE
!
      IF(TRIM(T3D_FILES(T3DSEO)%NAME).NE.'') THEN
        IF(INIT_FPR) THEN
          INIT_FPR=.FALSE.
          IF((NCSIZE.GT.1 .AND. IPID.EQ.0).OR.(NCSIZE.LE.1)) THEN
            NSEO_FPR=T3D_FILES(T3DSEO)%LU
            IF(LNG.EQ.LNG_FR) THEN
              WRITE(NSEO_FPR,*) 'TITRE = "FLUX POUR ',TRIM(TITCAS),'"'
            ELSEIF(LNG.EQ.LNG_EN) THEN
              WRITE(NSEO_FPR,*) 'TITLE = "FLUXES FOR ',TRIM(TITCAS),'"'
            ENDIF
            WRITE(NSEO_FPR,*) 'VARIABLES = TIME',
     &         (' '//TRIM(CHAIN(ISEC)%DESCR),ISEC=1,NSEC)
          ENDIF
          IF(NCSIZE.GT.1) THEN
            ALLOCATE(WORK_FPR(NSEC), STAT=ERR)
            IF(ERR.NE.0) THEN
              WRITE(LU,*)
     &          'FLUXPR_TELEMAC3D: ERROR ALLOCATING WORK_FPR:',ERR
              CALL PLANTE(1)
              STOP
            ENDIF
          ENDIF
        ENDIF
        ! DEADLOCK WITH WRITE AND P_SUM IN AN IMPLIED WRITE LOOP
        ! BECAUSE IT IS ONLY MASTER TO WRITE THE MESSAGE...
        IF(NCSIZE.GT.1) THEN
          DO ISEC=1,NSEC
            WORK_FPR(ISEC) = P_SUM(FLX(ISEC))
          END DO
          IF(IPID.EQ.0)
     &      WRITE(NSEO_FPR, FMT=FMTZON) TPS,
     &                     (WORK_FPR(ISEC), ISEC=1,NSEC)
        ELSE
          WRITE(NSEO_FPR, FMT=FMTZON) TPS, (FLX(ISEC), ISEC=1,NSEC)
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
