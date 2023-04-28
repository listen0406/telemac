!                         ******************
                          MODULE OBS_TURBINE
!                         ******************
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Module containing all subroutines to deal with obstacles
!+        defined as masked or porous areas through which fluxes
!+        are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HRW by M.S. TURNBULL
!+        together with S.E. BOURBAN
!
!details
!+       One polyline can be used by multiple obstacle definitions
!+         for instance if weirs of different crests are placed
!+         within the same barrier.
!+       Only one polyline can be used to mask an aera.
!+       The upstream and downstream sides of a polyline depends on
!+         the orientation of the polyline - upstream is on the right
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : IPID
      USE OBS_GEOMETRY, ONLY : OBS_GEO, OBJ_OBSTACLE, OBJ_VARIABLE
!
      IMPLICIT NONE
!
!======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      TYPE OBJ_TURBINE
!
        INTEGER OLAW,NOBS
!
!        INTEGER N9M, N14M
!        DOUBLE PRECISION D
!        DOUBLE PRECISION BETAEBB, BETAFLOOD
!        DOUBLE PRECISION A0TURBINE, CWTURBINE
!        DOUBLE PRECISION HRATED, PMAX, HMIN, HINT
!        DOUBLE PRECISION B1, B2, B3, B4, C1, C2, C3, C4
!        DOUBLE PRECISION E1, E2, E3, E4, F1, F2, F3, F4
!
!        DOUBLE PRECISION AT9M, AT14M, K
!        DOUBLE PRECISION R1, R2, R3, R4, U1, U2, U3, U4
!        DOUBLE PRECISION S1, S2, S3, S4, V1, V2, V3, V4
!        DOUBLE PRECISION P9Q1, P9Q2, P9Q3, P9Q4
!        DOUBLE PRECISION P14Q1, P14Q2, P14Q3, P14Q4
!        DOUBLE PRECISION P9P1, P9P2, P9P3, P9P4
!        DOUBLE PRECISION P14P1, P14P2, P14P3, P14P4, PLC
!
!        DOUBLE PRECISION TSTART, AREA, WIDTH
!        DOUBLE PRECISION L(12), H(12), PL(12), PH(12)
!
        LOGICAL AREACURVE
!
        INTEGER :: NWORD = 6
        CHARACTER(LEN=32) :: KWORD(6) = (/
     &    'TYPE OF IMPLEMENTATION          ' ,    !  1: GEO%OMSK
     &    'TYPE OF HYDRAULIC LAW           ' ,    !  2: OLAW
     &    'NUMBER OF TURBINES WITHIN       ' ,    !  3: NOBS
     &    'TIME RELAXATION FACTOR          ' ,    !  4: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !  5: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   !  6: GEO%EINF
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_VARIABLE) :: VAR
!
      END TYPE OBJ_TURBINE
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      INTEGER N_TURBINES
      TYPE(OBJ_TURBINE), ALLOCATABLE, DIMENSION(:) :: OBS_TBI
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_TBI_BLOCKAGE
!                       ***************************
!
     &( J,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: J,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
!
      INTEGER I, N1,N2, NE, IP
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     OBS_TBI(J)%GEO%OMSK:
!     1: MASKEL IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     2: POROS IS MODIFIED ONLY WHERE THE OBSTACLE CROSSES THE MESM
!     3: MASKEL IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!     4: POROS IS MODIFIED WITHIN THE EPAI-ZONE OF THE OBSTACLE
!
!     _________________________________________________________________
!     SIMPLEST MASKING / POROSITY
!
!     USE OF MASKOB
      IF( OBS_TBI(J)%GEO%OMSK.EQ.1 .OR.
     &    OBS_TBI(J)%GEO%OMSK.EQ.3 ) THEN
        DO I = 1,OBS_TBI(J)%GEO%NELMSK
          OBS_TBI(J)%GEO%BLOCKAL(I) = 0.D0
        ENDDO
!     USE OF POROS
      ELSEIF( OBS_TBI(J)%GEO%OMSK.EQ.2 .OR.
     &        OBS_TBI(J)%GEO%OMSK.EQ.4 ) THEN
        DO I = 1,OBS_TBI(J)%GEO%NELMSK
          OBS_TBI(J)%GEO%BLOCKAL(I) = 1.D0
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_TBI_BLOCKAGE
!
!======================================================================
!
!                       **************************
                        SUBROUTINE GET_TBI_SOURCES
!                       **************************
!
     &( J,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: J,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
!
      INTEGER I, N1,N2, NE, IP
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!
!
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_TBI_SOURCES
!
!======================================================================
!
      END MODULE OBS_TURBINE
