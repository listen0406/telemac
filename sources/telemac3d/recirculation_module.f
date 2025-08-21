      MODULE RECIRCULATION_MODULE
      USE BIEF

      INTEGER, PARAMETER :: MAXPLANT = 100
      INTEGER, PARAMETER :: MAXINPUTS = 100

      CHARACTER(LEN=20) :: PLANT_NAME(MAXPLANT)
      CHARACTER(LEN=1)  :: OUT_TYPE(MAXPLANT), INTAKE_TYPE(MAXPLANT)
      INTEGER :: SRC(MAXPLANT, MAXINPUTS), SINK(MAXPLANT, MAXINPUTS)
      INTEGER :: NPLANT, N_SOURCES(MAXPLANT), N_SINKS(MAXPLANT)
      INTEGER :: N_LIQBND_OUT(MAXPLANT), N_LIQBND_IN(MAXPLANT)
      INTEGER :: LIQBND_IN(MAXPLANT, MAXINPUTS)
      INTEGER :: LIQBND_OUT(MAXPLANT, MAXINPUTS)
      DOUBLE PRECISION :: DILUTION_FACTOR(MAXPLANT)

      END MODULE RECIRCULATION_MODULE
!
! Routines to allow reading of keywords and data from recirculation file
!                   ***************************
                    SUBROUTINE FIND_KEYWORD_END
!                   ***************************
!
     &(JCOL,ILONG,ICOL,LIGNE,LONGLI)
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief   FOR RECIRCULATION DATA, IDENTIFIES SECTION OF STRING 
!+       CONTAINING KEYWORD               
!        
!history  E JONES/T BENSON  (HRW)
!+        08/07/2025
!                  
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ICOL           |-->| START COLUMN OF DATA
!| ILONG          |<->| LENGTH OF DATA STRING
!| JCOL           |<->| END COLUMN OF DATA
!| LIGNE          |<->| DATA LINE
!| LONGLI         |-->| MAXIMUM NUMBER OF CHARACTERS IN LINE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: ICOL,LONGLI
      CHARACTER(LEN=*), INTENT(INOUT) :: LIGNE*(*)
      INTEGER, INTENT(OUT) :: JCOL, ILONG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I2,PREVAL, PREV
      EXTERNAL PREVAL, PREV
!
!-----------------------------------------------------------------------
!
!     Find end of keyword (before equals sign)
      I2 = PREVAL(ICOL+1,LIGNE,'=',':','=')
!     CASE WHERE '=' IS ON THE FOLLOWING LINE
      IF(I2.GT.LONGLI) I2 = LONGLI
      JCOL = PREV(I2,LIGNE)
      ILONG = JCOL - ICOL + 1
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!                   ***************************
                    SUBROUTINE FIND_VALUE_START
!                   ***************************
!
     &(ICOL,LIGNE,LONGLI)
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief   FOR RECIRCULATION DATA, IDENTIFIES START OF SECTION OF DATA   
!+       STRING CONTAINING DATA AFTER KEYWORD AND = HAVE BEEN FOUND   
!        
!history  E JONES/T BENSON  (HRW)
!+        08/07/2025  
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ICOL           |<->| START OF DATA
!| LIGNE          |<->| DATA STRING
!| LONGLI         |<->| MAXIMUM NUMBER OF CHARACTERS IN DATA STRING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: ICOL,LONGLI
      CHARACTER(LEN=*), INTENT(INOUT) :: LIGNE*(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER PREVAL, NEXT
      EXTERNAL PREVAL, NEXT
!
!-----------------------------------------------------------------------
!
      ICOL = PREVAL(ICOL+1,LIGNE,'=',':','=')
!     CASE WHERE '=' IS ON THE FOLLOWING LINE
      IF(ICOL.GT.LONGLI) THEN
        ICOL = NEXT(LONGLI,LIGNE)
      ELSE
        ICOL = NEXT(ICOL+1,LIGNE)
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!                   *************************
                    SUBROUTINE FIND_VALUE_END
!                   *************************
!
     &(JCOL,ICOL,LIGNE,LONGLI,ISLAST,ISRANGE)
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief   FOR RECIRCULATION DATA, IDENTIFIES END OF DATA STRING  
!+       CONTAINING DATA                
!        
!history  E JONES/T BENSON  (HRW)
!+        08/07/2025  
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ICOL           |<->| FIRST CHARACTER OF DATA
!| ISLAST         |<->| LAST CHARACTER IS AT POSITION LONGLI
!| ISRANGE        |<->| NUMERIC LIST IS DEFINED AS A RANGE
!| JCOL           |<->| LAST CHARACTER OF DATA
!| LIGNE          |<->| DATA STRING
!| LONGLI         |<->| MAXIMUM NUMBER OF CHARACTERS IN DATA STRING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: ICOL,LONGLI
      INTEGER, INTENT(OUT) :: JCOL
      CHARACTER(LEN=*), INTENT(INOUT) :: LIGNE*(*)
      LOGICAL, INTENT(OUT) :: ISLAST, ISRANGE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER PREVAL
      EXTERNAL PREVAL
!
!-----------------------------------------------------------------------
!
      ISLAST  = .FALSE.
      ISRANGE = .FALSE.
      JCOL = PREVAL(ICOL+1,LIGNE,',',';','-')
!     Check for last value
      IF(JCOL.GT.LONGLI) ISLAST = .TRUE.
!     Check for range token ('-')
      IF(JCOL.LE.LONGLI) THEN 
        IF(LIGNE(JCOL:JCOL).EQ.'-') ISRANGE = .TRUE.
      ENDIF
      JCOL = JCOL-1 ! we want the number only
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!                   ***************************
                    SUBROUTINE READ_SOURCE_NUMS
!                   ***************************
!
     &(ICOL,LIGNE,LONGLI,PN,PLANT_NAME,KEYWORD,NSS,SS,MAXPLANT,MAXSRC)
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief   FOR RECIRCULATION DATA, READS LIST OF SOURCE OR SINKS   
!+       CONNECTED TO CURRENT PLANT           
!        
!history  E JONES/T BENSON  (HRW)
!+        08/07/2025  
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ICOL           |<->| FIRST CHARACTER OF DATA
!| KEYWORD        |-->| KEYWORD PART OF DATA STRING
!| LIGNE          |<->| DATA STRING
!| LONGLI         |<->| MAXIMUM NUMBER OF CHARACTERS IN DATA STRING
!| MAXPLANT       |-->| MAXIMUM NUMBER OF PLANTS ALLOWED
!| MAXSRC         |-->| MAXIMUM NUMBER OF SOURCE POINTS ALLOWED
!| NSS            |<->| NUMBER OF SOURCES OR SINKS IN LIST
!| PLANT_NAME     |<->| NAME OF PLANT
!| PN             |-->| PLANT NUMBER
!| SS             |<->| LIST OF SOURCES OR SINKS FOR PLANT
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: MAXPLANT,MAXSRC
      INTEGER, INTENT(INOUT) :: ICOL,LONGLI,SS(MAXPLANT,MAXSRC)
      INTEGER, INTENT(OUT) :: NSS
      INTEGER, INTENT(IN)  :: PN
      CHARACTER(LEN=*), INTENT(INOUT) :: LIGNE*(*)
      CHARACTER(LEN=*), INTENT(INOUT) :: PLANT_NAME*(*)
      CHARACTER(LEN=*), INTENT(IN) :: KEYWORD*(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL ISLAST,ISRANGE, WASRANGE
      INTEGER M,JCOL,ILONG,SSNUM,SSNUM_BEFORE,I
      INTEGER NEXT
      EXTERNAL NEXT
!
!-----------------------------------------------------------------------
!
! read outfall or intake source keyword and numbers
      ICOL = NEXT(ICOL+1,LIGNE)
      CALL FIND_KEYWORD_END(JCOL,ILONG,ICOL,LIGNE,LONGLI)
      IF(LIGNE(ICOL:JCOL).NE.KEYWORD) THEN
        WRITE(LU,*) 'PLANT ', PLANT_NAME
        WRITE(LU,*) 'EXPECTED ',KEYWORD,', GOT ',LIGNE(ICOL:JCOL)
        STOP
      ENDIF

! loop through sources (can be on more than one line)
      CALL FIND_VALUE_START(ICOL,LIGNE,LONGLI)
      NSS = 0
      WASRANGE = .FALSE.
10    CONTINUE

      ! finds the next delimiter (minus 1) or returns LONGLI if last value
      CALL FIND_VALUE_END(JCOL,ICOL,LIGNE,LONGLI,ISLAST,ISRANGE)
      M = LEN(TRIM(LIGNE(ICOL:JCOL)))
      READ(LIGNE(ICOL:(ICOL+M-1)),'(I3)' ) SSNUM
      IF(WASRANGE) THEN ! fill range
        ! loop from previous number to new number
        DO I=SSNUM_BEFORE+1,SSNUM
          NSS = NSS+1 ! increment source number
          SS(PN,NSS) = I
        ENDDO
      ELSE ! just fill the single number
        NSS = NSS+1 ! increment source number
        SS(PN,NSS) = SSNUM
      ENDIF

      IF(ISRANGE) THEN
        WASRANGE = .TRUE. ! remember for next time
        SSNUM_BEFORE = SSNUM
      ELSE
        WASRANGE = .FALSE.  ! reset
      ENDIF

      ICOL = JCOL+1
      IF(.NOT.ISLAST) THEN
        ! got to next number
        ICOL = NEXT(ICOL+1,LIGNE)
        GOTO 10
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
