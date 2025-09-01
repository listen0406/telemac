!> @brief COMPUTES FLUXES THROUGH CONTROL SECTIONS
!!        AND SUMS THEM UP TO OBTAIN OSCILLATING VOLUMES.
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
!! @param[in]     TPS    TIME
!! @param[in]     NSEG   NUMBER OF SEGMENTS
!! @param[in]     NCSIZE NUMBER OF PROCESSORS
!! @param[in]     CUMFLO KEY-WORD: PRINTING CUMULATED FLOWRATES
      SUBROUTINE FLUXPR
     &(NSEC,CTRLSC,FLX,VOLNEG,VOLPOS,INFO,TPS,NSEG,NCSIZE,CUMFLO)
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_MAX,P_MIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NSEC,NCSIZE
      INTEGER, INTENT(IN)          :: CTRLSC(*)
      INTEGER, INTENT(IN)          :: NSEG(NSEC)
      LOGICAL, INTENT(IN)          :: INFO,CUMFLO
      DOUBLE PRECISION, INTENT(IN) :: FLX(NSEC),TPS
      DOUBLE PRECISION, INTENT(IN) :: VOLNEG(NSEC),VOLPOS(NSEC)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER ISEC,II
!
!-----------------------------------------------------------------------
!
      IF(.NOT.INFO) THEN
        RETURN
      ENDIF
!
      IF(NCSIZE.LE.1) THEN
!
        DO ISEC = 1,NSEC
!
          IF(CUMFLO) THEN
            WRITE(LU,131) ISEC,CTRLSC(1+2*(ISEC-1)),
     &                    CTRLSC(2+2*(ISEC-1)),
     &                    FLX(ISEC),
     &                    VOLNEG(ISEC),
     &                    VOLPOS(ISEC)
          ELSE
            WRITE(LU,137) ISEC,CTRLSC(1+2*(ISEC-1)),
     &                    CTRLSC(2+2*(ISEC-1)),
     &                    FLX(ISEC)
          ENDIF
!
        ENDDO
!
      ELSE
!
        DO ISEC = 1,NSEC
!         SECTIONS ACROSS 2 SUB-DOMAINS WILL HAVE NSEG=0 OR -1
!         AND -1 WANTED HERE FOR RELEVANT MESSAGE
          II=P_MIN(NSEG(ISEC))
!
          IF(II.GE.0) THEN
!
            WRITE(LU,133) ISEC,CTRLSC(1+2*(ISEC-1)),
     &                    CTRLSC(2+2*(ISEC-1)),
     &                    P_MIN(FLX(ISEC))+P_MAX(FLX(ISEC)),
     &                    P_MIN(VOLNEG(ISEC)),
     &                    P_MAX(VOLPOS(ISEC))
!
          ELSE
!
            WRITE(LU,135) ISEC,CTRLSC(1+2*(ISEC-1)),
     &                    CTRLSC(2+2*(ISEC-1))
          ENDIF
!
        ENDDO
!
      ENDIF
!
131   FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (BETWEEN POINTS ',1I5,' AND ',1I5,')',//,5X,
     &               'DISCHARGE: '                 ,G16.7,/,5X,
     &               'NEGATIVE VOLUME THROUGH THE SECTION: ',G16.7,/,
     &               5X,
     &               'POSITIVE VOLUME THROUGH THE SECTION: ',G16.7)
137   FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (BETWEEN POINTS ',1I5,' AND ',1I5,')',//,5X,
     &               'DISCHARGE: '                 ,G16.7)
135   FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (BETWEEN POINTS ',1I5,' AND ',1I5,')',//,5X,
     &               'ACROSS TWO SUB-DOMAINS, NO COMPUTATION')
133   FORMAT(1X,/,1X,'CONTROL SECTION NUMBER ',1I2,
     &               ' (BETWEEN POINTS ',1I5,' AND ',1I5,')',//,5X,
     &               'DISCHARGE: '                 ,G16.7,/,5X,
     &               'NEGATIVE VOLUME THROUGH THE SECTION: ',G16.7,/,5X,
     &               'POSITIVE VOLUME THROUGH THE SECTION: ',G16.7)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
