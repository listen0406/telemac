!                   ***************************
                    SUBROUTINE READ_RECIRC_FILE
!                   ***************************
!
     &(F_REC, FILES)
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    READS THE RECIRCULATION FILE ON CHANNEL F_REC
!+        
!
!history  E JONES/T BENSON  (HRW)
!+        08/07/2025  
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| F_REC          |-->| FILE POINTER
!| FILES          |-->| FILE STRUCTURE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  
!
      USE RECIRCULATION_MODULE
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_DAMOCLES
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE), INTENT(IN) :: FILES(*)
      INTEGER, INTENT(IN) :: F_REC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=72) :: LIGNE
      INTEGER I,J,ICOL,JCOL,ILONG,NEXT
!
!-----------------------------------------------------------------------
!
      NFIC=FILES(F_REC)%LU
      J=0
      N_LIQBND_IN=0
      N_LIQBND_OUT=0
      N_SINKS=0
      N_SOURCES=0
      LIQBND_IN=0
      LIQBND_OUT=0
      SRC=0
      SINK=0
      DILUTION_FACTOR=1.D0

! new stuff for reading like a steering file
      LONGLI = 72
      RETOUR = .FALSE.
 100  CONTINUE
 ! find keyword start index
      ICOL = LONGLI
 !
 !  reads next line in file on channel NFIC
 !
      ICOL = NEXT(ICOL+1,LIGNE)
 !
      ! check for end of file
      IF(RETOUR) GOTO 200
      CALL FIND_KEYWORD_END(JCOL,ILONG,ICOL,LIGNE,LONGLI)
!
      IF(LIGNE(ICOL:JCOL).NE.'PLANT') THEN
        WRITE(LU,*) 'PLANT ', PLANT_NAME(J)
        WRITE(LU,*) 'EXPECTED PLANT GOT ', LIGNE(ICOL:JCOL)
        STOP
      ENDIF
      ! increment plant counter
      J=J+1

! read plant name
      CALL FIND_VALUE_START(ICOL,LIGNE,LONGLI)
      PLANT_NAME(J)=TRIM(LIGNE(ICOL:))
      ICOL=LONGLI

      WRITE (LU,*) 'SETTING UP RECIRCULATION FOR PLANT ',PLANT_NAME(J)

!======================
! OUTFALLS
!======================

! read outfall information
      WRITE(LU,*) 'READING OUTFALL'
! get outfall type keyword
      ICOL = NEXT(ICOL+1,LIGNE)
      CALL FIND_KEYWORD_END(JCOL,ILONG,ICOL,LIGNE,LONGLI)
      IF(LIGNE(ICOL:JCOL).NE.'OUTFALL_TYPE') THEN
        WRITE(LU,*) 'PLANT ', PLANT_NAME(J)
        WRITE(LU,*) 'EXPECTED OUTFALL_TYPE GOT ',LIGNE(ICOL:JCOL)
        STOP
      ENDIF

! read outfall type, just get first letter ('S' or 'B')
      CALL FIND_VALUE_START(ICOL,LIGNE,LONGLI)
      OUT_TYPE(J)=LIGNE(ICOL:ICOL)
      ICOL=LONGLI  ! point to end of line

! source outfall
      IF(OUT_TYPE(J) == 'S') THEN
        WRITE(LU,*) 'OUTFALL FOR PLANT ', J,' IS A SOURCE'
!
! Read source numbers
        CALL READ_SOURCE_NUMS(ICOL,LIGNE,LONGLI,J,PLANT_NAME(J),
     &                        'OUTFALL_SOURCES',N_SOURCES(J),SRC,
     &                        MAXPLANT,MAXINPUTS)

! read dilution factor
        ICOL = NEXT(ICOL+1,LIGNE)
        CALL FIND_KEYWORD_END(JCOL,ILONG,ICOL,LIGNE,LONGLI)
        IF(LIGNE(ICOL:JCOL).NE.'DILUTION_FACTOR') THEN
          WRITE(LU,*) 'PLANT ',PLANT_NAME(J),
     &                'EXPECTED DILUTION_FACTOR GOT ',
     &                LIGNE(ICOL:JCOL)
          STOP
        ENDIF
        CALL FIND_VALUE_START(ICOL,LIGNE,LONGLI)
        READ(LIGNE(ICOL:), '(F8.3)') DILUTION_FACTOR(J)

! boundary outfall
      ELSEIF(OUT_TYPE(J) == 'B') THEN
        WRITE (LU,*) 'OUTFALL FOR PLANT ', J, ' IS A BOUNDARY'

! Read source numbers
        CALL READ_SOURCE_NUMS(ICOL,LIGNE,LONGLI,J,PLANT_NAME(J),
     &                        'OUTFALL_LIQBND',N_LIQBND_OUT(J),
     &                        LIQBND_OUT,MAXPLANT,MAXINPUTS)
      ENDIF
      ICOL=LONGLI  ! point to end of line

!======================
! INTAKES
!======================

! read intake information
      WRITE(LU,*) 'READING INTAKES'
! get intake type keyword
      ICOL = NEXT(ICOL+1,LIGNE)
      CALL FIND_KEYWORD_END(JCOL,ILONG,ICOL,LIGNE,LONGLI)
      IF(LIGNE(ICOL:JCOL).NE.'INTAKE_TYPE') THEN
        WRITE(LU,*) 'PLANT ', PLANT_NAME(J)
        WRITE(LU,*) 'EXPECTED INTAKE_TYPE GOT ', LIGNE(ICOL:JCOL)
      ENDIF

! read intake type, just get first letter ('S' or 'B')
      CALL FIND_VALUE_START(ICOL,LIGNE,LONGLI)
      INTAKE_TYPE(J)=LIGNE(ICOL:ICOL)
      ICOL=LONGLI  ! point to end of line

! source intake
      IF(INTAKE_TYPE(J) == 'S') THEN
        WRITE(LU,*) 'INTAKE FOR PLANT ', J,' IS A SOURCE'
! Read source numbers
        CALL READ_SOURCE_NUMS(ICOL,LIGNE,LONGLI,J,PLANT_NAME(J),
     &                        'INTAKE_SOURCES',N_SINKS(J),SINK,
     &                        MAXPLANT,MAXINPUTS)
! boundary intake
      ELSEIF(INTAKE_TYPE(J) == 'B') THEN
        WRITE(LU,*) 'INTAKE FOR PLANT ', J, ' IS A BOUNDARY'
! Read source numbers
        CALL READ_SOURCE_NUMS(ICOL,LIGNE,LONGLI,J,PLANT_NAME(J),
     &                        'INTAKE_LIQBND',N_LIQBND_IN(J),LIQBND_IN,
     &                        MAXPLANT,MAXINPUTS)
      ENDIF

      GOTO 100

 200  CONTINUE
!
      WRITE(LU,*) 'END OF RECIRCULATION FILE'
!
      NPLANT=J
      DO I=1,NPLANT
        WRITE(LU,*) 'PLANT     : ', PLANT_NAME(I)
        IF(N_SINKS(I).GT.0) THEN
          WRITE(LU,*) 'SINKS     : ', SINK(I,1:N_SINKS(I))
        ELSEIF(N_LIQBND_IN(I).GT.0) THEN
          WRITE(LU,*) 'INTAKE BOUNDARY : ',
     &                LIQBND_IN(I,1:N_LIQBND_IN(I))
        ENDIF
        IF(N_SOURCES(I).GT.0) THEN
          WRITE(LU,*) 'SOURCES   : ', SRC(I,1:N_SOURCES(I))
        ELSEIF(N_LIQBND_OUT(I).GT.0) THEN
          WRITE(LU,*) 'OUTFALL BOUNDARY : ',
     &                LIQBND_OUT(I,1:N_LIQBND_OUT(I))
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
