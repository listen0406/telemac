!> @brief IMPOSES FLUX BOUNDARY CONDITIONS,
!!        WITH AN ASSUMPTION OF AFFINITY WITH THE
!!        VELOCITY PROFILES AT THE ENTRANCE.
!!
!! @param[in]     Q      PRESCRIBED VALUE OF DISCHARGE
!! @param[in,out] UBOR   PRESCRIBED BOUNDARY CONDITION ON VELOCITY U
!! @param[in,out] VBOR   PRESCRIBED BOUNDARY CONDITION ON VELOCITY V
!! @param[in,out] U      X-COMPONENT OF VELOCITY
!! @param[in,out] V      Y-COMPONENT OF VELOCITY
!! @param[in]     H      WATER DEPTH
!! @param[in]     NUMLIQ LIQUID BOUNDARY NUMBER OF BOUNDARY POINTS
!! @param[in]     IFRLIQ RANK OF LIQUID BOUNDARY
!! @param[in,out] WORK1  WORK BIEF_OBJ STRUCTURE
!! @param[in,out] WORK2  WORK BIEF_OBJ STRUCTURE
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     MASK   BLOCK OF MASKS FOR BOUNDARY CONDITIONS
!! @param[in,out] MESH   MESH STRUCTURE
      SUBROUTINE DEBIMP
     &(Q,UBOR,VBOR,U,V,H,NUMLIQ,IFRLIQ,WORK1,WORK2,NPTFR,MASK,MESH)
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPTFR,IFRLIQ
      INTEGER, INTENT(IN)             :: NUMLIQ(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: UBOR(NPTFR),VBOR(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: MASK(*),Q
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
      TYPE(BIEF_OBJ), INTENT(IN)      :: H
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: WORK1,WORK2,U,V
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,IELM,N,IELEB
!
      DOUBLE PRECISION Q1
!
      INTRINSIC ABS
!
!=======================================================================
!     COMPUTES FLUX
!=======================================================================
!
!  IN THE FOLLOWING LOOP ONE RESTRICTS THE MASK OF DIRICHLETS SEGMENTS
!  TO THOSE OF THE LIQUID BOUNDARY NUMBER IFRLIQ. AS NUMLIQ IS
!  DEFINED AT NODES, ONE RISKS AN ERROR FOR THE SEGMENT FOLLOWING
!  THE LAST NODE ON THE BOUNDARY. IN FACT THIS SEGMENT WILL BE SOLID
!  AND WILL HAVE A MASK ALREADY SET TO ZERO.
!
      CALL OS( 'X=0     ' , X=WORK1 )
!
      DO IELEB=1,MESH%NELEB
        K=MESH%IKLBOR%I(IELEB)
        IF(NUMLIQ(K).EQ.IFRLIQ) WORK1%R(IELEB)=MASK(IELEB)
      ENDDO
!
      IELM=11
      CALL OS('X=0     ', X=WORK2)
      CALL VECTOR(WORK2,'=','FLUBDF          ',IELBOR(IELM,1),
     &            1.D0,H,H,H,U,V,V,MESH,.TRUE.,WORK1)
!     SIGN CONVENTION REVERSED BETWEEN USER AND CODE
!     FOR THE USER: POSITIVE DISCHARGE = ENTERING
!     FOR THE CODE: U.N < 0 = ENTERING
      Q1 = - BIEF_SUM(WORK2)
      IF(NCSIZE.GT.1) Q1 = P_SUM(Q1)
!
      IF(ABS(Q1).LT.1.D-10) THEN
!
!       ZERO FLUX: WARNING MESSAGE
!
        IF(ABS(Q).GT.1.D-10) THEN
          WRITE(LU,31) IFRLIQ
31        FORMAT(1X,'DEBIMP: PROBLEM ON BOUNDARY NUMBER ',1I6     ,/,1X,
     &              '        GIVE A VELOCITY PROFILE             ',/,1X,
     &              '        IN THE BOUNDARY CONDITIONS FILE     ',/,1X,
     &              '        OR CHECK THE WATER DEPTHS.          ',/,1X,
     &              '        OTHER POSSIBLE CAUSE:               ',/,1X,
     &              '        SUPERCRITICAL ENTRY WITH FREE DEPTH ',/,1X,
     &              '        IN THIS CASE GIVE A POSITIVE DEPTH  ',/,1X,
     &              '        IN THE INITIAL CONDITIONS           ',/,1X,
     &              '        OR PRESCRIBE THE DEPTH AT THE ENTRANCE.')
          CALL PLANTE(1)
          STOP
        ELSE
          Q1 = 1.D0
        ENDIF
!
      ENDIF
!
!=======================================================================
!   COMPUTES UBOR AND VBOR
!=======================================================================
!
      DO K=1,NPTFR
!
        IF(NUMLIQ(K).EQ.IFRLIQ) THEN
          N=MESH%NBOR%I(K)
          UBOR(K) = UBOR(K) * Q / Q1
          VBOR(K) = VBOR(K) * Q / Q1
!         WE DO NOT LET THE PREVIOUS UBOR WHICH IS ONLY A PROFILE
!         THIS HAS AN EFFECT AT LEAST IN PROPIN_TELEMAC2D
!         WHICH IS CALLED BEFORE THE TREATMENT OF DIRICHLET CONDITIONS
          U%R(N) = UBOR(K)
          V%R(N) = VBOR(K)
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
