!                   ****************
                    SUBROUTINE PROPA
!                   ****************
!
     &(F,     B,  ELT,    ETA,   FRE,   NPOIN3, NPOIN2,
     & NDIRE, NF, COURAN, TRA01)
!
!***********************************************************************
! TOMAWAC   V7P0
!***********************************************************************
!
!brief    ADVECTION STEP.
!+                INTERPOLATES AT THE FOOT OF THE CHARACTERISTICS.
!
!history  F. MARCOS (LNH)
!+        05/12/95
!+        V1P0
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  G.MATTAROLO (EDF - LNHE)
!+        23/06/2011
!+        V6P1
!+   Translation of French names of the variables in argument
!
!history  J-M HERVOUET (EDF LAB, LNHE)
!+        25/11/2014
!+        V7P0
!+   Bug corrected: size of array WSHZ for POST_INTERP was not correct
!+   in the call, as TRA01(1,2), TRA01(1,4) was needed.
!+   Moreover the real size of TRA01 is (NPOIN3,6), not (NPOIN3,8), see
!+   point_tomawac.f. Intent completed.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| B              |-->| JACOBIAN TO TRANSFORM N(KX,KY) INTO F(FR,TETA)
!| COURAN         |-->| LOGICAL INDICATING IF THERE IS A CURRENT
!| ELT            |-->| NUMBERS OF THE ELEMENTS 2D OF THE
!|                |   | POINTS TO BE ADVECTED
!| ETA            |-->| NUMBERS OF THE LAYERS OF THE
!|                |   | POINTS TO BE ADVECTED
!| F              |<->| WAVE ACTION DENSITY OR VARIANCE DENSITY
!|                |   | DIRECTIONAL SPECTRUM
!| FRE            |-->| NUMBER OF THE FREQUENCIES OF THE
!|                |   | POINTS TO BE ADVECTED
!| IKLE_EXT       |-->| TRANSITION BETWEEN LOCAL AND GLOBAL NUMBERING
!|                |   | OF THE 2D MESH (IN AN EXTENDED FORM)
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| NPOIN3         |-->| NPOIN2*NDIRE
!| SHF            |-->| BARYCENTRIC COORDINATES ALONG F OF THE
!|                |   | NODES IN THEIR ASSOCIATED FREQUENCIES "FRE"
!| SHP            |-->| BARYCENTRIC COORDINATES OF THE NODES IN
!|                |   | THEIR ASSOCIATED 2D ELEMENT "ELT"
!| SHZ            |-->| BARYCENTRIC COORDINATES ALONG TETA OF THE
!|                |   | NODES IN THEIR ASSOCIATED LAYER "ETA"
!| TRA01          |<->| WORK TABLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TOMAWAC, EX_PROPA => PROPA
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      USE STREAMLINE, ONLY : POST_INTERP
      USE DECLARATIONS_TELEMAC, ONLY : NAMECODE, KENT
      USE DECLARATIONS_TOMAWAC, ONLY : SSHP1, SSHZ, SSHF, T3_01, T3_02,
     &     STSTOT, ITR01, IKLE_EXT, ISUB, MESH3D, UPDATE_CHAR,
     &     DT,TRA39,NSPROP,TSOU, NSADV, CGBN, MESH,STRA40, IELM2,
     &     LIFBOR
!     STSTOT IS HERE A WORK TABLE
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN3,NPOIN2,NDIRE,NF
!
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: B(NPOIN2,NF)
      DOUBLE PRECISION, INTENT(INOUT) :: TRA01(NPOIN3,6)
      INTEGER, INTENT(INOUT) :: ELT(NPOIN3,NF),ETA(NPOIN3,NF)
      INTEGER, INTENT(INOUT) :: FRE(*)
      LOGICAL, INTENT(IN)    :: COURAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IFF,I,I3,IDIRE
      INTEGER :: SIZ_ISUB, SIZ_FRE, JF_ISUB, JF_FRE
      INTEGER, ALLOCATABLE :: TMP_ISUB(:)
      INTEGER :: ITER,ITER2, UPDATE_MODE
      DOUBLE PRECISION :: DTLOC
      
! for action density conservation )fully corrcetive method)
      DOUBLE PRECISION :: ALPHA, DMPLUS,DMMIN,DMOBC, TMP
      INTEGER :: IPTFR
      INTEGER, PARAMETER :: KREFL = 8
      !todo, move to declaratiosn_telemac

!
!----------------------------------------------------------------------
!
!     WITH CURRENT ALL FUNCTION MUST BE BUILT BEFORE INTERPOLATION
!     AS ALL FREQUENCIES WILL BE USED TOGETHER
!

!volume for action balance conservations
!TODO: store as global variable and use in other subroutines as well
      CALL VECTOR(STRA40,'=','MASBAS          ',IELM2,1.D0,STRA40,
     &             STRA40,STRA40,STRA40,STRA40,STRA40,
     &             MESH,.FALSE.,STRA40,ASSPAR=.FALSE.)


      DO ITER =1,NSPROP
        DO ITER2= 1,NSADV
        
!Action density conservation. Initialisation
           DMPLUS = 0.0D0
           DMMIN  = 0.0D0
           DMOBC  = 0.0D0

          !Determine whether to remote remote streamlines
          IF (UPDATE_CHAR) THEN
            IF(ITER2.EQ.1.AND.ITER.EQ.1) THEN
                UPDATE_MODE = 1
            ELSE
                UPDATE_MODE = 2
            ENDIF
          ELSE
            UPDATE_MODE = 0
          ENDIF

          IF(COURAN) THEN
            DO IFF=1,NF
              DO IDIRE=1,NDIRE
                DO I=1,NPOIN2
                  I3=I+(IDIRE-1)*NPOIN2+(IFF-1)*NPOIN3
                  STSTOT%R(I3)=F(I,IDIRE,IFF)*B(I,IFF)
                ENDDO
              ENDDO
            ENDDO
          ENDIF
          DTLOC = DT/DBLE(NSPROP)
!
!     NOW FREQUENCY PER FREQUENCY
!
          DO IFF=1,NF
           !temporary, because we do not take influence of frequencies into account
           DMPLUS = 0.0D0
           DMMIN  = 0.0D0
           DMOBC  = 0.0D0

!
!       COPY OF F*B INTO T3_01=TRA02 ?
!
            IF(.NOT.COURAN) THEN
              DO IDIRE=1,NDIRE
                DO I=1,NPOIN2
                  I3=I+(IDIRE-1)*NPOIN2
                  STSTOT%R(I3)=F(I,IDIRE,IFF)*B(I,IFF)
                ENDDO
              ENDDO
            ENDIF

!Action density conservation. Flux at the boundary. Note that all fluxes (on open and closed boundary) are taken into account.
!Still think about this.
            DO IPTFR=1,MESH%NPTFR
              I = MESH%NBOR%I(IPTFR)

              IF(LIFBOR(IPTFR).EQ.KENT) THEN
              !open boundary. only take into account incoming waves
                DO IDIRE = 1,NDIRE
                  DMOBC  = DMOBC +
     &           DTLOC*F(I,IDIRE,IFF)*MAX(CGBN(IPTFR,IDIRE,IFF),0.0D0)
                ENDDO
              ELSEIF(LIFBOR(IPTFR).EQ.KREFL) THEN
              !reflection. this is difficult (reflection coeffcient need to be taken into account in some way.) todo
              ELSE
              !wall. only take into account outgoing waves
                DO IDIRE = 1,NDIRE
                  DMOBC  = DMOBC +
     &           DTLOC*F(I,IDIRE,IFF)*MIN(CGBN(IPTFR,IDIRE,IFF),0.0D0)
                ENDDO
              ENDIF
            ENDDO
!
            IF(NCSIZE.GT.1) THEN
              SIZ_ISUB = NPOIN3
              JF_ISUB = IFF
            ELSE
              SIZ_ISUB = 1
              JF_ISUB = 1
            ENDIF
            IF(COURAN.OR.NAMECODE(1:7).EQ.'TELEMAC') THEN
              SIZ_FRE = NPOIN3
              JF_FRE = IFF
            ELSE
              SIZ_FRE = 1
              JF_FRE = 1
            ENDIF
            ! Memory optimisation (intel debug)
            ALLOCATE(TMP_ISUB(SIZ_ISUB))
            TMP_ISUB = ISUB((JF_ISUB-1)*SIZ_ISUB+1:JF_ISUB*SIZ_ISUB)
            CALL POST_INTERP(STSTOT,T3_02,SSHP1%ADR(IFF)%P%R,
     &                   SSHZ%ADR(IFF)%P%R,SSHF%ADR(IFF)%P%R,
     &                   IKLE_EXT%I,IKLE_EXT%DIM1,1,
     &                   NPOIN2,ELT(1,IFF),ETA(1,IFF),
     &                   FRE((JF_FRE-1)*SIZ_FRE+1:JF_FRE*SIZ_FRE),
     &                   TMP_ISUB,
     &                   3,NDIRE,41,NPOIN3,
     &                   NPOIN2,TRA01,TRA01(1,4),
     &                   T3_01%R,ITR01(1:NPOIN3),
     &                   ITR01(NPOIN3+1:2*NPOIN3),
     &                   ITR01(2*NPOIN3+1:3*NPOIN3),
     &                   NPOIN3,
     &                   .TRUE.,
!                         PERIODICITY
     &                   COURAN,
!                        storing characteristics
     &                   UPDATE_MODE=UPDATE_MODE,IND_CHAR=IFF)
!                        4D
            DEALLOCATE(TMP_ISUB)
!
            IF(NCSIZE.GT.1) CALL PARCOM(T3_02,1,MESH3D)

!
!----------------------------------------------------------------------
!           !action density conservation (note that a factor DTETA*DF is omitted)
            ! this is possible here, because we do not have transport in f-space
            !TODO: add df term when doing full wci

            DO I=1,NPOIN3
              !max statement for consistency. ststot should also be positive (because there was a max statement previously)
              TMP = STRA40%R(MOD(I-1,NPOIN2)+1)*
     &           (MAX(T3_02%R(I),0.0D0)-STSTOT%R(I))
              IF(TMP.GE.0.0D0 )THEN
                 DMPLUS = DMPLUS + TMP
              ELSE
                 !this makes dmmin negative
                 DMMIN = DMMIN + TMP
              ENDIF
            ENDDO

            IF (NCSIZE.GT.1) THEN
              DMOBC  = P_SUM(DMOBC)
              DMMIN  = P_SUM(DMMIN)
              DMPLUS = P_SUM(DMPLUS)
            ENDIF
            IF (DMPLUS.GT.0.0D0) THEN
              TMP = DMOBC/DMPLUS
              ALPHA  = 0.5D0*TMP + SQRT(0.25D0*TMP**2-DMMIN/DMPLUS)
            ELSEIF (ABS(DMOBC).GT.0.0D0) THEN
              ALPHA = DMMIN/DMOBC
            ELSEIF(ABS(DMMIN).LT.0.0D0)THEN
               WRITE (LU,*) 'UNSOLVABLE MASS BALANCE ISSUE'
!              CALL PLANTE(1)
            ENDIF
            !only for debugging
            alpha = 1.0d0
!            write (lu,*) iff, alpha, dmmin,dmplus,dmobc

!----------------------------------------------------------------------

!
!       FINAL COMPUTATION OF F
!          note that in the implementation as it is done now, transport in f-space is ignored
!          this is ok for scaldis coast (where it is fixed), but not for the official version!
!
            DO IDIRE=1,NDIRE
              DO I=1,NPOIN2
                I3=I+(IDIRE-1)*NPOIN2
!               MAX(..,0.D0) SEEMS NECESSARY, WHERE F BECOMES < 0 ??
!                F(I,IDIRE,IFF)=MAX(T3_02%R(I3)/B(I,IFF),0.D0)
                 !adapted for action density conservation
                 !ststot was already checked the time step before, so it could not be negative
                 IF (T3_02%R(I3).GE.STSTOT%R(I3)) THEN
                   TMP = (1.0D0-ALPHA)*STSTOT%R(I3) +
     &               ALPHA*MAX(T3_02%R(I3),0.0D0)
                  ELSE
                   TMP = (1.0D0-1.0D0/ALPHA)*STSTOT%R(I3) +
     &               MAX(T3_02%R(I3),0.0D0)/ALPHA
                  ENDIF
                 F(I,IDIRE,IFF)=TMP/B(I,IFF)
              ENDDO
            ENDDO
!
          ENDDO! iff
        ENDDO !iter nsadv

        !only apply here in case multiply substeps are used. 
        !In case only one is used, we dont use it to stay backwar compatible.
        IF (TSOU.AND.NSPROP.GT.1) THEN
           CALL SMALLSCALEBWC(F,NF, NDIRE, NPOIN2, TRA39, DTLOC)
        ENDIF
      ENDDO!iter nsprop
!
!-----------------------------------------------------------------------
!
      RETURN
      END

