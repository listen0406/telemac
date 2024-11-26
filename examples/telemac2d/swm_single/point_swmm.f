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
      USE INTERFACE_SWMM
      USE, INTRINSIC :: ISO_C_BINDING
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
! <#>if defined HAVE_SWMM
      WRITE(*,*) "go into subroutine point_swmm"
!     _________________________________________________________________
!     - READ SWMM NETWORK DEFINITION FILE AND ALLOCATE GEOMETRY
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        CALL READ_FIC_SWM_GEOMETRY( FILSWI%LU )
        WRITE(*,*) "swmm geometry read -->", FILSWI
      ENDIF
!
!     _________________________________________________________________
!     - CLOSE SWMM FILES FOR SWMM TO RE-OPEN BASED ON NEW NAMES
!       (WITH C-COMPATIBLE END OF STRING)
!
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        WRITE(*,*) "swmm geometry close"
        CLOSE(FILSWI%LU)
        CLOSE(FILSWO%LU)
        CLOSE(FILSWR%LU)
      ENDIF
!
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        CALL SWMM_OPEN( 'T2DSWI' // C_NULL_CHAR,
     &    'T2DSWR' // C_NULL_CHAR, 'T2DSWO' // C_NULL_CHAR )
        CALL SWMM_START( .TRUE. )
        WRITE(*,*) "swmm open"
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     MATCHUP THE NETWORK GEOMERTY WITH THAT OF TELEMAC
!
      IF( N_CTRLJCTS.GT.0 ) THEN
        WRITE(*,*) "swmm match up start"
        DO J = 1,N_CTRLJCTS
!
        CALL MATCHUP( J,MESH,MESH%IKLE%I,MESH%NELMAX )
        WRITE(*,*) "swmm match up end"
        WRITE(*,*) "swmm from name get num start"
         OBS_SWM(J)%SID = FROM_NAME_GET_NUM
     &    ( TRIM(OBS_SWM(J)%GEO%NAME) // C_NULL_CHAR )
!
        WRITE(*,*) "swmm from name get num end"
      ENDDO

      ENDIF
!
! <#>else
!      WRITE(LU,*) '/!\ INCONSISTENCY IN YOUR COMPILATION OF TELEMAC:'
!      WRITE(LU,*) '    THE LIBRARY SWMM IS CALLED FOR BUT HAVE_SWMM'
!      WRITE(LU,*) '    HAS NOT BEEN INCLUDED IN THE COMPILATION'
!      CALL PLANTE(1)
! <#>endif
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      RETURN
      END
