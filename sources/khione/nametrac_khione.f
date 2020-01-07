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
!      USE INTERFACE_KHIONE, EX_NAMETRAC_KHIONE => NAMETRAC_KHIONE
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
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
!     1. ~~> FRAZIL
        CALL ADDTRACER(NAMETRAC,NTRAC,
     &    IND_F,.TRUE.,
     &    'FRASIL          ','FRAZIL          ','VOLUME FRACTION ')
!     2. ~~> TEMPERATURE
        CALL ADDTRACER(NAMETRAC,NTRAC,
     &    IND_T,.TRUE.,
     &    'TEMPERATURE     ','TEMPERATURE     ','   oC           ')
!     3. ~~> SALINITY
        CALL ADDTRACER(NAMETRAC,NTRAC,
     &    IND_S,.FALSE.,
     &    'SALINITE        ','SALINITY        ','   ppt          ' )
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
