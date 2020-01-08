!                      **************************
                       SUBROUTINE NAMETRAC_KHIONE
!                      **************************
!
     &  (NAMETRAC,NTRAC)
!
!
!***********************************************************************
! KHIONE      V7P3
!***********************************************************************
!
!brief    Gives names to tracers added by the ice modelling component
!
!history  F. HUANG (CLARKSON U.) AND S.E. BOURBAN (HRW)
!+        11/11/2016
!+        V7P3
!+        Coupling TELEMAC-2D with KHIONE (ice modelling component)
!+        Initial developments
!
!history  F. SOUILLE (EDF)
!+        30/09/2019
!+        V8P0
!+        Fixed name and unit of frazil (conc to volumic fraction)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NAMETRAC |<--| ARRAY OF NAMES OF TRACERS
!| NTRAC    |-->| MODIFYING NUMBER OF TRACER IF NECESARY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE
      USE DECLARATIONS_TELEMAC
!      USE INTERFACE_KHIONE, EX_NAMETRAC_KHIONE => NAMETRAC_KHIONE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER            :: IFRA,I,K
      CHARACTER(LEN=2)   :: CHAR2
!
      INTEGER          , INTENT(INOUT)::  NTRAC
      CHARACTER(LEN=32), INTENT(INOUT)::  NAMETRAC(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL :: FOUND
!
!-----------------------------------------------------------------------
!
      FOUND = .FALSE.
!
!-----------------------------------------------------------------------
!
!     ADDING TRACERS WHEN RELEVANT
!
      IF( ( THERMAL_BUDGET ).OR. ( CLOGGING ) ) THEN
        FOUND = .TRUE.
!
!       ~~> TEMPERATURE
        CALL ADDTRACER(NAMETRAC,NTRAC,
     &    IND_T,.TRUE.,
     &    'TEMPERATURE     ','TEMPERATURE     ','   oC           ')
!
!       ~~> SALINITY
        CALL ADDTRACER(NAMETRAC,NTRAC,
     &    IND_S,.FALSE.,
     &    'SALINITE        ','SALINITY        ','   ppt          ' )
!
!       ~~> FRAZIL MULTI-CLASS
        IFRA = 1
        IF(NC_FRA.GT.1) THEN
          IND_FRA = NTRAC+1
          DO I=1,NC_FRA
            WRITE(CHAR2,'(I2)') IFRA
            IFRA = IFRA + 1
            CALL ADDTRACER(NAMETRAC,NTRAC,K,.TRUE.,
     &        'FRASIL' //ADJUSTL(CHAR2)//'  ',
     &        'FRAZIL' //ADJUSTL(CHAR2)//'  ',
     &        'VOLUME FRACTION ')
          ENDDO
!       ~~> FRAZIL MONO-CLASS
        ELSE
          CALL ADDTRACER(NAMETRAC,NTRAC,
     &      IND_FRA,.TRUE.,
     &      'FRASIL          ',
     &      'FRAZIL          ',
     &      'VOLUME FRACTION ')
        ENDIF
!
!     3.: STATIC ICE COVER
      ELSEIF( ICOVER_IMPACT ) THEN
!
        FOUND = .TRUE.
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!     UNKNOWN PROCESS
!
      IF(.NOT.FOUND ) THEN
        WRITE(LU,*) 'NAMETRAC_KHIONE: UNKNOWN ICE PROCESS'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
