!                       *********************
                        SUBROUTINE POINT_SWMM
!                       *********************
!
     &( FILSWI,FILSWO,FILSWR,MESH )
!
!***********************************************************************
!  SWMM V8P5
!***********************************************************************
!
!brief
!+      Memory allocation of all arrays required to couple
!+        TELEMAC and SWMM. It also calls SWMM_OPEN.
!+
!+      SWMM is the open source software from the US-EPA
!+        (Storm Water Management Model), which predicts runoff
!+        quantity and quality from drainage systems
!+      SWMM is written in C++. The TELEMAC module SWMM provides
!+        Fortran interfaces to the main C++ function of SWMM.
!
!history  S.E.BOURBAN (EDF), D.TINGYU, Z.YUE, Z.LU (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+   First version for testing calls to SWMM in a stand alone mode.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FILSWI         |-->| SWMM STEERING FILE
!| FILSWO         |-->| SWMM RESULT FILE
!| FILSWR         |-->| SWMM REPORTING FILE
!| MESH           |-->| REFERENCE TO THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
#if defined HAVE_SWMM
      USE INTERFACE_SWMM
#endif
      USE BIEF_DEF, ONLY: BIEF_FILE, BIEF_MESH
      USE OBS_SWMM
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE), INTENT(INOUT) :: FILSWI,FILSWO,FILSWR
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     - READ SWMM NETWORK DEFINITION FILE AND ALLOCATE GEOMETRY
      CALL READ_FIC_SWM_GEOMETRY( FILSWI%LU )
!
!     _________________________________________________________________
!     - CLOSE FILES FOR SWMM ON ALL PROCESSORS IN ORDER TO RE-OPEN THEM
!       ON ONLY ONE PROCESSOR, BASED ON THEIR MODIFIED NAMES
!       (WITH C-COMPATIBLE END OF STRING)
!
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        CLOSE(FILSWI%LU)
        CLOSE(FILSWO%LU)
        CLOSE(FILSWR%LU)
      ENDIF
!
#if defined HAVE_SWMM
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        CALL SWMM_OPEN( 'T2DSWI' // C_NULL_CHAR,
     &    'T2DSWR' // C_NULL_CHAR, 'T2DSWO' // C_NULL_CHAR )
        CALL SWMM_START( .TRUE. )
      ENDIF
#endif
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     MATCHUP THE NETWORK GEOMERTY WITH THAT OF TELEMAC
!
      IF( N_CTRLJCTS.GT.0 ) THEN
        DO J = 1,N_CTRLJCTS
!
          OBS_SWM(J)%SID = 0
          CALL MATCHUP( J,MESH,MESH%IKLE%I,MESH%NELMAX )
#if defined HAVE_SWMM
          IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
            OBS_SWM(J)%SID = FROM_NAME_GET_NUM
     &        ( TRIM(OBS_SWM(J)%GEO%NAME) // C_NULL_CHAR )
          ENDIF
          OBS_SWM(J)%SID = P_MAX( OBS_SWM(J)%SID )
#endif
!
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      RETURN
      END
