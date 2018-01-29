!                     ************************
                      SUBROUTINE OUTPUT_RICE2D
!                     ************************
!
     &(TITLE,NPOIN,AT,LT,MESH,DATE,TIME,ISHEAD,ISMESH,ISVARS)
!
!***********************************************************************
! RICE2D   V7P3
!***********************************************************************
!
!brief    "WRAPPER" FOR WRITE_HEADER, WRITE_MESH AND DESIMP SO THAT
!+            OUTPUTS CAN BE DONE FROM WITHIN TELEMAC-2D WHEN USING
!+            THE COUPLED MODEL RATHER THAN CONFLICTING PRINTOUT
!+            PERIODS, VARSOR, MAXVAR, ETC.
!
!history  F. HUANG (CLARKSON U.) AND S.E. BOURBAN (HRW)
!+        11/11/2016
!+        V7P3
!+        Coupling TELEMAC-2D with RICE-2D (ice modelling component)
!+        Initial developments
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT             |-->| CURRENT TIME IN SECONDS
!| LT             |-->| CURRENT NUMBER OF OF TIME STEP
!| NPOIN          |-->| NUMBER OF NODES
!| ISHEAD         !-->| 1: WRITE HEADER; 0: DOES NOT WRITE HEADER
!| ISMESH         !-->| 1: WRITE MESH; 0: DOES NOT WRITE MESH
!| ISVARS         !-->| 1: WRITE VARS; 0: DOES NOT WRITE VARS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_RICE2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=72),     INTENT(IN) :: TITLE
      TYPE(BIEF_MESH),       INTENT(IN) :: MESH
      INTEGER, DIMENSION(3), INTENT(IN) :: DATE
      INTEGER, DIMENSION(3), INTENT(IN) :: TIME
      DOUBLE PRECISION,      INTENT(IN) :: AT
      INTEGER,               INTENT(IN) :: LT,NPOIN
      LOGICAL,               INTENT(IN) :: ISHEAD,ISMESH,ISVARS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     PREPARES THE RESULTS FILE FOR RICE2D
!
!     ______________________________________________________________
!     HEADER
      IF( ISHEAD ) THEN
!
        CALL WRITE_HEADER(
     &    ICE_FILES(ICERES)%FMT,  ! RESULTS FILE FORMAT
     &    ICE_FILES(ICERES)%LU,   ! LU FOR RESULTS FILE
     &    TITLE,                  ! TITLE
     &    MAXVAR,                 ! MAX NUMBER OF OUTPUT VARIABLES
     &    TEXTE,                  ! NAMES OF OUTPUT VARIABLES
     &    SORLEO)                 ! PRINT TO FILE OR NOT
!
      ENDIF
!
!     ______________________________________________________________
!     MESH
      IF( ISMESH ) THEN
!
        CALL WRITE_MESH(
     &    ICE_FILES(ICERES)%FMT,  ! RESULTS FILE FORMAT
     &    ICE_FILES(ICERES)%LU,   ! LU FOR RESULTS FILE
     &    MESH,
     &    1,                      ! NUMBER OF PLANES /NA/
     &    DATE,                   ! START DATE
     &    TIME,                   ! START TIME
     &    T1,T2)                  ! TEMPORARY ARRAYS
!
      ENDIF
!
!     ______________________________________________________________
!     TIME VARIABLES
! /!\ TODO: CALL PRERES_RICE2D( IMP,LEO )
      IF( ISVARS ) THEN
!
        CALL BIEF_DESIMP(
     &    ICE_FILES(ICERES)%FMT,  ! RESULTS FILE FORMAT
     &    VARSOR,                 ! POINTERS TO CORE VARIABLES
     &    NPOIN,                  ! NUMBER OF POINTS IN THE LOCAL MESH
     &    ICE_FILES(ICERES)%LU,   ! LU FOR RESULTS FILE
     &    'STD',
     &    AT,LT,
     &    LISPRD,LEOPRD,
     &    SORLEO,SORIMP,
     &    MAXVAR,TEXTE,0,0 ) !,
!     &               IIMP=IMP,ILEO=LEO,COMPGRAPH=COMPLEO)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
