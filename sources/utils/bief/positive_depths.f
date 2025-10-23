!> @brief SUPPRESSES NEGATIVE DEPTHS BY A LIMITATION OF FLUXES.
!!
!! @param[in,out] T1             WORK ARRAY
!! @param[in,out] T2             WORK ARRAY
!! @param[in,out] T3             WORK ARRAY
!! @param[in,out] T4             WORK ARRAY
!! @param[in,out] H              NEW DEPTH
!! @param[in]     HN             OLD DEPTH
!! @param[in,out] MESH           MESH STRUCTURE
!! @param[in,out] FLODEL         FLUXES GIVEN BY SEGMENT
!!                               MAY BE COMPUTED HERE (SEE COMPUTE-FLODEL)
!!                               OR SIMPLY GIVEN. AT THE EXIT, THE REAL FLUX
!!                               TRANSMITTED IS GIVEN BACK.
!! @param[in]     COMPUTE_FLODEL IF YES, COMPUTE FLODEL HERE
!! @param[in,out] FLBOR          BOUNDARY FLUXES
!! @param[in]     DT             TIME STEP
!! @param[in]     UNSV2D         INVERSE OF INTEGRAL OF BASIS FUNCTIONS
!! @param[in]     NPOIN          NUMBER OF POINTS IN THE MESH
!! @param[in]     GLOSEG1        FIRST POINT OF SEGMENTS
!! @param[in]     GLOSEG2        SECOND POINT OF SEGMENTS
!! @param[in]     NBOR           GLOBAL NUMBERS OF BOUNDARY POINTS
!! @param[in]     NPTFR          NUMBER OF BOUNDARY POINTS
!! @param[in]     SMH            SOURCE TERMS
!! @param[in]     YASMH          IF(YES) SMH MUST BE TAKEN INTO ACCOUNT
!! @param[in,out] PLUIE          RAIN IN A BIEF_OBJ, IN M/S
!! @param[in]     RAIN           IF YES, THERE IS RAIN OR EVAPORATION
!! @param[in]     OPTSOU         OPTION FOR SOURCES 1: NORMAL 2: DIRAC
!! @param[in,out] FLULIM         PER SEGMENT: PERCENTAGE OF FLUX THAT HAS NOT
!!                               BEEN TRANSMITTED AT THE END OF THE ALGORITHM
!! @param[in]     LIMPRO         TYPE OF BOUNDARY CONDITIONS
!!                               IF EQUAL TO KDIR: PRESCRIBED DEPTH.
!! @param[in]     HBOR           PRESCRIBED DEPTHS AT BOUNDARIES
!! @param[in]     KDIR           CONVENTION FOR DIRICHLET BOUNDARY CONDITION
!! @param[in]     INFO           IF YES, PRINTING INFORMATION ON LISTING
!! @param[in,out] FLOPOINT       FLUXES GIVEN BY POINTS (ELEMENT BY ELEMENT)
!! @param[in]     NAMECODE       NAME OF CALLING CODE (GAIA, TELEMAC2D, ETC.)
!! @param[in]     OPTION         OPTION OF ALGORITHM FOR EDGE-BASED ADVECTION
!!                               1: TRIANGLES, COMPATIBLE WITH ERIA
!!                               2: SEGMENTS, COMPATIBLE WITH NERD
!! @param[in]     NITMAX         MAXIMUM NUMBER OF ITERATIONS
!! @param[in]     DOFLULIM       OPTIONAL, IF YES DOES ARRAY FLULIM
!! @param[out]    FLULIMEBE      AS FLULIM BUT GIVEN PER ELEMENT
!!                               HENCE FLULIMEBE(NELMAX,3)
!! @param[in]     DOFLULIMEBE    OPTIONAL, IF YES DOES ARRAY FLULIMEBE
      SUBROUTINE POSITIVE_DEPTHS
     &(T1,T2,T3,T4,H,HN,MESH,FLODEL,COMPUTE_FLODEL,FLBOR,DT,
     & UNSV2D,NPOIN,GLOSEG1,GLOSEG2,NBOR,NPTFR,
     & SMH,YASMH,PLUIE,RAIN,OPTSOU,FLULIM,LIMPRO,HBOR,KDIR,INFO,
     & FLOPOINT,NAMECODE,OPTION,NITMAX,DOFLULIM,FLULIMEBE,DOFLULIMEBE)
!
      USE BIEF, EX_POSITIVE_DEPTHS => POSITIVE_DEPTHS
      USE INTERFACE_PARALLEL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NPTFR,OPTSOU,KDIR,OPTION
      INTEGER, INTENT(IN)             :: NITMAX
      INTEGER, INTENT(IN)             :: GLOSEG1(*),GLOSEG2(*)
      INTEGER, INTENT(IN)             :: NBOR(NPTFR)
      INTEGER, INTENT(IN)             :: LIMPRO(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: DT,HBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: FLULIM(*)
      TYPE(BIEF_MESH),INTENT(INOUT)   :: MESH
      DOUBLE PRECISION, INTENT(INOUT) :: FLOPOINT(MESH%NELMAX,3)
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T1,T2,T3,T4,FLODEL,H,FLBOR
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: PLUIE
      TYPE(BIEF_OBJ), INTENT(IN)      :: UNSV2D,HN,SMH
      LOGICAL, INTENT(IN)             :: YASMH,INFO,RAIN,COMPUTE_FLODEL
      CHARACTER(LEN=24)               :: NAMECODE
      LOGICAL, INTENT(IN), OPTIONAL   :: DOFLULIM,DOFLULIMEBE
      DOUBLE PRECISION, INTENT(INOUT),
     &                      OPTIONAL, TARGET :: FLULIMEBE(MESH%NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL MAKEFLULIM,MAKEFLULIMEBE
      DOUBLE PRECISION, POINTER :: PT_FLULIMEBE(:,:)
!
!-----------------------------------------------------------------------
!
      IF(PRESENT(DOFLULIM)) THEN
        MAKEFLULIM=DOFLULIM
      ELSE
!       DEFAULT VALUE (FLULIM WAS ALWAYS DONE BEFORE INTRODUCING DOFLULIM)
        MAKEFLULIM=.TRUE.
        ENDIF
      IF(PRESENT(DOFLULIMEBE)) THEN
        MAKEFLULIMEBE=DOFLULIMEBE
      ELSE
!       DEFAULT VALUE (FLULIMEBE WAS NOT DONE BEFORE INTRODUCING DOFLULIMEBE)
        MAKEFLULIMEBE=.FALSE.
      ENDIF
!
      IF(MAKEFLULIMEBE.AND..NOT.PRESENT(FLULIMEBE)) THEN
        WRITE(LU,*) 'POSITIVE_DEPTHS: '
        WRITE(LU,*) 'MISSING ARGUMENT FLULIMEBE'
        CALL PLANTE(1)
        STOP
      ELSEIF(PRESENT(FLULIMEBE)) THEN
        PT_FLULIMEBE=>FLULIMEBE
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(OPTION.EQ.1) THEN
        CALL POSITIVE_DEPTHS_ERIA(T1,T2,T3,T4,H,HN,MESH,FLODEL,
     &                            COMPUTE_FLODEL,FLBOR,DT,
     &                            UNSV2D,NPOIN,GLOSEG1,GLOSEG2,
     &                            NBOR,NPTFR,SMH,YASMH,PLUIE,RAIN,
     &                            OPTSOU,LIMPRO,HBOR,KDIR,INFO,
     &                            FLOPOINT,NAMECODE,NITMAX,
     &                            MAKEFLULIMEBE,PT_FLULIMEBE)
      ELSEIF(OPTION.EQ.2) THEN
        CALL POSITIVE_DEPTHS_NERD(T1,T2,T4,H,HN,MESH,FLODEL,
     &                            COMPUTE_FLODEL,FLBOR,DT,
     &                            UNSV2D,NPOIN,GLOSEG1,GLOSEG2,
     &                            NBOR,NPTFR,SMH,YASMH,PLUIE,RAIN,
     &                            OPTSOU,FLULIM,LIMPRO,HBOR,KDIR,INFO,
     &                            FLOPOINT,NAMECODE,NITMAX,MAKEFLULIM)
      ELSE
        WRITE(LU,*) 'UNKNOWN OPTION IN POSITIVE_DEPTHS: ',OPTION
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END

