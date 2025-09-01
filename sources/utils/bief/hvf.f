!> @brief FOR FINITE VOLUMES ADVECTION, COMPUTES AN INTERMEDIATE DEPTH
!!        IF THERE ARE SUB-ITERATIONS.
!!
!! @param[in,out] H      WATER DEPTH AT TIME N+1
!! @param[in]     HN     WATER DEPTH AT TIME N
!! @param[in]     FXMAT  MATRIX FOR STORING FLUXES
!! @param[in]     UNSV2D INVERSE OF INTEGRALS OF TEST FUNCTIONS
!! @param[in]     DT     TIME STEP
!! @param[in]     FXBOR  FLUX ON BOUNDARIES (DEFINED ON ALL DOMAIN
!!                       AND ASSEMBLED IN PARALLEL)
!! @param[in]     SMH    SOURCE TERM IN CONTINUITY EQUATION
!! @param[in]     YASMH  IF YES, SMH MUST BE TAKEN INTO ACCOUNT
!! @param[in]     NSEG   NUMBER OF SEGMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     GLOSEG GLOBAL NUMBER OF THE 2 POINTS OF A SEGMENT
!! @param[in]     SIZGLO FIRST DIMENSION OF GLOSEG
!! @param[in]     NBOR   GLOBAL NUMBER OF BOUNDARY POINTS
!! @param[in]     OPTSOU OPTION FOR THE TREATMENT OF SOURCES
!!                       1: NORMAL  2: DIRAC
!!                       SEE PROPAG IN TELEMAC-2D
!! @param[in,out] T7     WORK BIEF_OBJ STRUCTURE
!! @param[in,out] MESH   MESh STRUCTURE
!! @param[in]     MSK    MSK : IF YES, MASKING OF DRY ELEMENTS
!! @param[in]     RAIN   IF YES: RAIN OR EVAPORATION
!! @param[in]     PLUIE  RAIN OR EVAPORATION, IN M/S
      SUBROUTINE HVF
     &(H,HN,FXMAT,UNSV2D,DT,FXBOR,SMH,YASMH,NSEG,NPOIN,NPTFR,GLOSEG,
     & SIZGLO,NBOR,OPTSOU,T7,MESH,MSK,RAIN,PLUIE)
!
      USE BIEF, EX_HVF => HVF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NSEG,NPOIN,NPTFR,OPTSOU,SIZGLO
      INTEGER, INTENT(IN)             :: GLOSEG(SIZGLO,2)
      INTEGER, INTENT(IN)             :: NBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: DT
      DOUBLE PRECISION, INTENT(INOUT) :: H(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: HN(NPOIN),UNSV2D(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: FXBOR(NPOIN),SMH(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: FXMAT(NSEG*2),PLUIE(NPOIN)
      LOGICAL, INTENT(IN)             :: YASMH,MSK,RAIN
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: T7
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,N
!
!-----------------------------------------------------------------------
!
      DO I = 1,NPOIN
        H(I) = HN(I)
      ENDDO
!
!     SOURCES
!
      IF(YASMH) THEN
        IF(OPTSOU.EQ.1) THEN
          DO I = 1,NPOIN
            H(I) = H(I) + DT*SMH(I)
          ENDDO
        ELSEIF(OPTSOU.EQ.2) THEN
          DO I = 1,NPOIN
            H(I) = H(I) + DT*UNSV2D(I)*SMH(I)
          ENDDO
        ENDIF
      ENDIF
!
!     RAIN OR EVAPORATION
!
      IF(RAIN) THEN
        DO I = 1,NPOIN
          H(I) = H(I) + DT*PLUIE(I)
        ENDDO
      ENDIF
!
      IF(NCSIZE.GT.1) THEN
        DO I = 1,NPOIN
          T7%R(I) = 0.D0
        ENDDO
        DO I = 1,NSEG
          T7%R(GLOSEG(I,1))=T7%R(GLOSEG(I,1))
     &                     -DT*UNSV2D(GLOSEG(I,1))*FXMAT(I)
          T7%R(GLOSEG(I,2))=T7%R(GLOSEG(I,2))
     &                     +DT*UNSV2D(GLOSEG(I,2))*FXMAT(I)
        ENDDO
        CALL PARCOM(T7,2,MESH)
        DO I = 1,NPOIN
          H(I) = H(I) + T7%R(I)
        ENDDO
      ELSE
        DO I = 1,NSEG
          H(GLOSEG(I,1))=H(GLOSEG(I,1))-DT*UNSV2D(GLOSEG(I,1))*FXMAT(I)
          H(GLOSEG(I,2))=H(GLOSEG(I,2))+DT*UNSV2D(GLOSEG(I,2))*FXMAT(I)
        ENDDO
      ENDIF
!
!     ON THE BOUNDARIES : BOUNDARY FLUX TERMS
!
      DO I=1,NPTFR
        N=NBOR(I)
        H(N) = H(N) - DT*UNSV2D(N)*FXBOR(N)
      ENDDO
!
!-----------------------------------------------------------------------
!
!     WHEN NEGATIVE DEPTHS APPEAR WHILE COMPUTING H, THE PREVIOUS
!     VALUE OF H IS KEPT
!
      IF(MSK) THEN
        DO I = 1,NPOIN
          IF(H(I).LT.0.D0) H(I) = MAX(1.D-2,HN(I))
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
