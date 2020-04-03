!                       ****************
                        SUBROUTINE MAJZZ
!                       ****************
!
     &  (W,FLUX,FLUX_OLD,AIRS,DT,NPOIN,SMH,HN,QU,QV,LT,GAMMA,NPTFR,NBOR,
     &   LIMPRO,XNEBOR,YNEBOR,KNEU,G,RAIN,PLUIE,H,EPS,ICIN,
     &   NTRAC,HT,HTN,FLUXT,FLUXT_OLD,SMTR,TORDER)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief      TIME INTEGRATION WITH NEWMARK SCHEME:
!!            U_(N+1)=U_N + DT*( (1-GAMMA)ACC_N +GAMMA*ACC_(N+1))
!!            ACC: IS THE ACCELERATION (FLUX BALANCE FOR FV)
!!            FOR GAMMA=0.5 THE SCHEME IS SECOND ORDER ACCURATE
!!            FOR GAMMA=1.0 THE SCHEME IS EULER EXPLICIT (FIRST ORDER)
!
!
!>@history  R. ATA (EDF-LNHE)
!!        03/15/2011
!!        V6P1
!!    CHANGE EXPLICIT EULER BY NEWMARK SCHEME
!!    GAMMA FIXES THE SCHEME ACCURACY (SEE BELOW)
!
!>@history  R. ATA (EDF-LNHE)
!!        01/07/2013
!!        V6P3
!!    cleaning
!
!>@history  R. ATA (EDF-LNHE)
!!        01/25/2013
!!        V7p0
!!    add normal projection of flux for liquid
!!    boundaries
!!    warning: its impact on mass balance is not taken into account
!!             to be considered for next release
!
!>@history  R. ATA
!!        25/12/2016
!!        V7P2
!!    include rain and evaporation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      AIRS      CELL AREAS
!>@param  [in]      DT        TIME STEP
!>@param  [in]      EPS       TOLERANCE FOR WETTING/DRYING
!>@param  [in,out]  FLUX      FLUX AT TIME N
!>@param  [in]      FLUX_OLD  FLUX AT TIME N-1
!>@param  [in,out]  FLUXT     FLUX FOR TRACER AT TIME N
!>@param  [in]      FLUXT_OLD FLUX FOR TRACER AT TIME N-1
!>@param  [in]      G         GRAVITY
!>@param  [in]      GAMMA     NEWMARK PARAMETER (SEE BELOW)
!>@param  [in]      HN        H AT TIME TN
!>@param  [in]      HTN       TRACER AT TIME N
!>@param  [in,out]  HT        TRACER AT TIME N+1
!>@param  [in]      ICIN      WHICH SCHEME
!>@param  [in]      KNEU      CONVENTION FOR NEUMANN POINT
!>@param  [in]      LIMPRO    BC TYPE
!>@param  [in]      LT        CURRENT TIME ITERATION
!>@param  [in]      NBOR      GLOBAL INDEX OF BOUNDARY NODES
!>@param  [in]      NPOIN     TOTAL NUMBER OF NODES
!>@param  [in]      NPTFR     TOTAL NUMNER OF BOUNDARY NODES
!>@param  [in]      NTRAC     NUMBER OF TRACERS
!>@param  [in]      PLUIE     RAIN
!>@param  [in,out]  QU        HU AT TIME TN
!>@param  [in,out]  QV        HV AT TIME TN
!>@param  [in]      RAIN      IF YES TAKE RAIN INTO ACCOUNT
!>@param  [in,out]  SMH       MASS SOURCE
!>@param  [in,out]  SMTR      SOURCE TERMS FOR TRACEUR
!>@param  [in]      XNEBOR    X COMPONENT OF THE OUTWARD UNIT NORMAL
!>@param  [in]      YNEBOR    Y COMPONENT OF THE OUTWARD UNIT NORMAL
!>@param  [in,out]  W         (H,HU,HV)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE BIEF
      USE INTERFACE_TELEMAC2D, EX_MAJZZ => MAJZZ
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,LT,NPTFR,KNEU,NTRAC
      INTEGER, INTENT(IN)             :: ICIN,TORDER
      INTEGER, INTENT(IN)             :: NBOR(NPTFR),LIMPRO(NPTFR,6)
      LOGICAL, INTENT(IN)             :: RAIN
      DOUBLE PRECISION, INTENT(IN)    :: XNEBOR(2*NPTFR),YNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: W(3,NPOIN),FLUX(NPOIN,3)
      DOUBLE PRECISION, INTENT(IN)    :: DT,EPS
      DOUBLE PRECISION, INTENT(IN)    :: FLUX_OLD(NPOIN,3),GAMMA
      DOUBLE PRECISION, INTENT(IN)    :: AIRS(NPOIN),HN(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: QU(NPOIN),QV(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: G,PLUIE(*),H(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN)
      TYPE(BIEF_OBJ), INTENT(IN)      :: HTN,FLUXT_OLD
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: HT
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: SMTR,FLUXT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,K,ITRAC
      DOUBLE PRECISION FACT,UNMGAMMA,UGN,W1,XNC
!
!
!=======================
!---- TEST FOR DT
!=======================
!
      IF(DT.LE.0.D0) THEN
        WRITE(LU,*)'*********************************************'
        WRITE(LU,*)'          WARNING: TIME STEP =0'
        WRITE(LU,*)'          IN MAJZZ SUBROUTINE...'
        WRITE(LU,*)'*********************************************'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!      PROJECTION ON THE NORMAL TO ELIMINATE THE TANGENT COMPONENT
!      ONLY FOR LIQUID BOUNDARY
!
      IF(ICIN.NE.0) THEN
        DO K=1,NPTFR
          I=NBOR(K)
          IF(LIMPRO(K,1).NE.KNEU) THEN
            !NORMALIZED NORMAL
            UGN =XNEBOR(K)*FLUX(I,2)+YNEBOR(K)*FLUX(I,3) ! TO RETRIEVE NORMAL COMPONENET OF UG
!           VGN =  0.D0  ! PUT TANGENTIAL COMPENENT =0
!           INVERSE ROTATION
            FLUX(I,2) = XNEBOR(K)*UGN
            FLUX(I,3) = YNEBOR(K)*UGN
          ENDIF
        ENDDO
      ENDIF
!
!++++++++++++++++++++++++++++++++++++
! TIME INTEGRATION
!++++++++++++++++++++++++++++++++++++
!
      IF(TORDER.EQ.1) THEN
!
!==========================
!---- EULER EXPLICIT SCHEME
!==========================
!
        DO I=1,NPOIN
          FACT=DT/AIRS(I)
!
!         HYDRO UPDATE
          W(1,I) = HN(I) + FACT*(FLUX(I,1)+SMH(I))
          IF(RAIN)W(1,I)=W(1,I)+DT*PLUIE(I)
          W(2,I) = QU(I) + FACT*FLUX(I,2)
          W(3,I) = QV(I) + FACT*FLUX(I,3)

!         TRACER UPDATE
          IF (NTRAC.GE.0) THEN
            DO ITRAC=1,NTRAC
              HT%ADR(ITRAC)%P%R(I) = HTN%ADR(ITRAC)%P%R(I)
     &            + FACT*(FLUXT%ADR(ITRAC)%P%R(I)
     &                   +SMTR%ADR(ITRAC)%P%R(I))
            ENDDO
          ENDIF
!
        ENDDO
!
      ELSEIF(TORDER.EQ.2) THEN
!
!==========================
!---- NEWMARK SCHEME
!==========================
!
        IF (GAMMA.LE.0.D0.OR.GAMMA.GE.1.D0) THEN
          WRITE(LU,*) 'MAJZZ: ERROR:NEWMARK COEFFICIENT MUST...'
          WRITE(LU,*) '... BE BETWEEN 0 AND 1: ',GAMMA
          CALL PLANTE(1)
          STOP
        ENDIF
!
        UNMGAMMA = 1.D0-GAMMA
!
!       - FOR GAMMA=0.5, THIS CHOICE GIVES ORDER 2 ACCURACY AND
!         THE SCHEME IS UNCONDITIALLY STABLE
!       - FOR USER WHO PREFERS (EULER) EXPLICIT SCHEME,
!         YOU HAVE TO PUT GAMMA=1
        DO I=1,NPOIN
          FACT=DT/AIRS(I)
!
!         FIRST TIME STEP
!         ---------------
          IF(LT.EQ.1)THEN
!           HYDRO UPDATE
            W(1,I) = HN(I) + FACT*(FLUX(I,1)+SMH(I) )
            IF(RAIN)W(1,I)=W(1,I)+DT*PLUIE(I)
            W(2,I) = QU(I) + FACT* FLUX(I,2)
            W(3,I) = QV(I) + FACT* FLUX(I,3)
!
!           TRACER UPDATE
            IF (NTRAC.GE.0) THEN
              DO ITRAC=1,NTRAC
                HT%ADR(ITRAC)%P%R(I) = HTN%ADR(ITRAC)%P%R(I)
     &              + FACT*(FLUXT%ADR(ITRAC)%P%R(I)
     &                     +SMTR%ADR(ITRAC)%P%R(I))
              ENDDO
            ENDIF
!
!         ----------------
          ELSE
!           HYDRO UPDATE
            W(1,I) = HN(I) + FACT*(UNMGAMMA*FLUX_OLD(I,1) +
     &                             GAMMA*FLUX(I,1)+SMH(I))
            IF(RAIN)W(1,I)=W(1,I)+DT*PLUIE(I)
            W(2,I) = QU(I) + FACT*(UNMGAMMA*FLUX_OLD(I,2) +
     &                       GAMMA*FLUX(I,2))
            W(3,I) = QV(I) + FACT*(UNMGAMMA*FLUX_OLD(I,3) +
     &                       GAMMA*FLUX(I,3))
!
!           TRACER UPDATE
            IF (NTRAC.GE.0) THEN
              DO ITRAC=1,NTRAC
                HT%ADR(ITRAC)%P%R(I) = HTN%ADR(ITRAC)%P%R(I) 
     &              + FACT*(UNMGAMMA*FLUXT_OLD%ADR(ITRAC)%P%R(I)
     &                     +GAMMA*FLUXT%ADR(ITRAC)%P%R(I)
     &                     +SMTR%ADR(ITRAC)%P%R(I))
              ENDDO
            ENDIF
!
          ENDIF
        ENDDO
      ENDIF
!
!     PROJECTION ON THE SLIPPING BOUNDARY CONDITIONS
!     **********************************************
!
      IF(ICIN.NE.0) THEN
!
        CALL CDLPROJ(NPOIN,NPTFR,NBOR,LIMPRO,XNEBOR,YNEBOR,KNEU,W)
!
        DO I =1,NPOIN
          IF(W(1,I).LE.1.D-12) W(1,I)=0.D0
          IF(ABS(W(2,I)).LE.1.D-12) W(2,I)=0.D0
          IF(ABS(W(3,I)).LE.1.D-12) W(3,I)=0.D0
        ENDDO
!
      ELSE
!
        XNC = 0.D0
        DO I=1,NPOIN
          IF(H(I).GT.EPS) THEN
           W1=SQRT((QU(I)/H(I))**2+(QV(I)/H(I))**2)+SQRT(G*H(I))
           IF(W1.GE.XNC) XNC = W1
           IF(W1.GE.50.D0) THEN
             QU(I) = 0.D0
             QV(I) = 0.D0
           ENDIF
          ENDIF
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
