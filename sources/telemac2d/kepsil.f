!> @brief DIFFUSION STEP FOR SOURCE TERMS (K-EPSILON MODEL).
!!
!! @param[in,out] AK          TURBULENT KINETIC ENERGY K AT TIME T(N+1)
!! @param[in,out] EP          TURBULENT ENERGY DISSIPATION AT TIME T(N+1)
!! @param[in,out] AKTILD      TURBULENT KINETIC ENERGY AFTER ADVECTION
!! @param[in,out] EPTILD      TURBULENT ENERGY DISSIPATION AFTER ADVECTION
!! @param[in]     AKN         TURBULENT KINETIC ENERGY K AT TIME T(N)
!! @param[in]     EPN         TURBULENT ENERGY DISSIPATION AT TIME T(N)
!! @param[in]     VISC        TURBULENT DIFFUSION
!! @param[in]     CF          ADIMENSIONAL FRICTION COEFFICIENT
!! @param[in]     U
!! @param[in]     V
!! @param[in]     HN          WATER DEPTH AT TIME T(N)
!! @param[in]     UCONV       X-COMPONENT OF ADVECTION VELOCITY FIELD
!! @param[in]     VCONV       Y-COMPONENT OF ADVECTION VELOCITY FIELD
!! @param[in,out] KBOR        TURBULENT KINETIC ENERGY ON BOUNDARIES
!! @param[in,out] EBOR        TURBULENT ENERGY DISSIPATION AT BOUNDARY
!! @param[in,out] LIMKEP      BOUNDARY CONDITIONS ON K AND EPSILON
!! @param[in]     IELMK       TYPE OF ELEMENT FOR EPSILON
!! @param[in]     IELME       TYPE OF ELEMENT FOR K
!! @param[in,out] SMK         RIGHT-HAND SIDE OF K EQUATION
!! @param[in,out] SME         RIGHT-HAND SIDE OF EPSILON EQUATION
!! @param[in,out] TM1         DIFFUSION MATRIX
!! @param[in,out] MAK         MATRIX FOR K EQUATION
!! @param[in,out] MAE         MATRIX FOR EPSILON EQUATION
!! @param[in,out] CM2         MATRIX
!! @param[in,out] TE1         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in,out] TE2         WORK BIEF_OBJ STRUCTURE FOR ELEMENTS
!! @param[in]     NPTFR       NUMBER OF BOUNDARY POINTS
!! @param[in]     DT          TIME STEP
!! @param[in]     MESH        MESH STRUCTURE
!! @param[in,out] T1          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T2          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] T3          WORK BIEF_OBJ STRUCTURE
!! @param[in,out] TB          BLOCK OF WORK ARRAYS
!! @param[in]     CMU         CONSTANT OF K-EPSILON MODEL
!! @param[in]     C1          CONSTANT OF K-EPSILON MODEL
!! @param[in]     C2          CONSTANT OF K-EPSILON MODEL
!! @param[in]     SIGMAK      CONSTANT OF K-EPSILON MODEL
!! @param[in]     SIGMAE      CONSTANT OF K-EPSILON MODEL
!! @param[in]     ESTAR       CONSTANT OF K-EPSILON MODEL
!! @param[in]     SCHMIT      CONSTANT OF K-EPSILON MODEL
!! @param[in]     KMIN        MINIMUM K IF CLIPPING
!! @param[in]     KMAX        K MINIMUM ET MAXIMUM EN CAS DE CLIPPING
!! @param[in]     EMIN        MINIMUM EPSILON IF CLIPPING
!! @param[in]     EMAX        MAXIMUM EPSILON IF CLIPPING
!! @param[in]     INFOKE      IF YES, INFORMATION ON LINEAR SYSTEMS
!! @param[in]     MSK         IF YES, THERE IS MASKED ELEMENTS
!! @param[in]     MASKEL      MASKING OF ELEMENTS
!!                            =1. : NORMAL   =0. : MASKED ELEMENT
!! @param[in]     MASKPT      MASKING PER POINT
!!                            =1. : NORMAL   =0. : MASKED
!! @param[in]     S           VOID STRUCTURE
!! @param[in,out] SLVK        STRUCTURE WITH SOLVER OPTIONS FOR K
!! @param[in,out] SLVEP       STRUCTURE WITH SOLVER OPTIONS FOR E
!! @param[in]     ICONV       TYPE OF ADVECTION ON K AND EPSILON
!!                            1 : CHARACTERISTICS
!!                            2 : SUPG, ...
!! @param[in]     YASMH
!! @param[in]     YAFLULIM
!! @param[in]     FLULIM
!! @param[in]     YAFLULIMEBE
!! @param[in]     FLULIMEBE
      SUBROUTINE KEPSIL
     &(AK,EP,AKTILD,EPTILD,AKN,EPN,VISC,CF,U,V,HN,UCONV,VCONV,
     & KBOR,EBOR,LIMKEP,IELMK,IELME,
     & SMK,SME,TM1,MAK,MAE,CM2,TE1,TE2,NPTFR,DT,
     & MESH,T1,T2,T3,TB,CMU,C1,C2,SIGMAK,SIGMAE,ESTAR,SCHMIT,
     & KMIN,KMAX,EMIN,EMAX,
     & INFOKE,MSK,MASKEL,MASKPT,S,SLVK,SLVEP,ICONV,YASMH,
     & YAFLULIM,FLULIM,YAFLULIMEBE,FLULIMEBE)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D, ONLY : AM2,H,MAXADV,
     & HPROP,ZCONV,SOLSYS,MASKTR,NCO_DIST,NSP_DIST,OPTADV_KE,
     & SMH,UNSV2D,V2DPAR,VOLU2D,TB2,DM1,OPTSOU,FLBOR,FLBORTRA,
     & II01,II02,XTMP01
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(SLVCFG), INTENT(INOUT)  :: SLVK,SLVEP
      INTEGER, INTENT(IN)          :: ICONV,NPTFR
      INTEGER, INTENT(INOUT)       :: LIMKEP(NPTFR,2)
      INTEGER, INTENT(IN)          :: IELMK,IELME
      LOGICAL, INTENT(IN)          :: INFOKE,MSK,YASMH,YAFLULIM
      LOGICAL, INTENT(IN)          :: YAFLULIMEBE
      DOUBLE PRECISION, INTENT(IN) :: KMIN,KMAX,EMIN,EMAX,SCHMIT
      DOUBLE PRECISION, INTENT(IN) :: CMU,C1,C2,SIGMAK,SIGMAE,ESTAR
      DOUBLE PRECISION, INTENT(IN) :: DT
!     MATRIX STRUCTURES
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TM1,MAK,MAE,CM2
!     VECTOR STRUCTURES
      TYPE(BIEF_OBJ), INTENT(IN)    :: UCONV,VCONV,AKN,EPN
      TYPE(BIEF_OBJ), INTENT(IN)    :: FLULIM,FLULIMEBE
      TYPE(BIEF_OBJ), INTENT(INOUT) :: AKTILD,EPTILD
      TYPE(BIEF_OBJ), INTENT(IN)    :: HN,VISC,U,V,MASKEL,S,MASKPT,CF
      TYPE(BIEF_OBJ), INTENT(INOUT) :: KBOR,EBOR
      TYPE(BIEF_OBJ), INTENT(INOUT) :: T1,T2,T3,AK,EP,SMK,SME,TE1,TE2
!     MESH STRUCTURE
      TYPE(BIEF_MESH) :: MESH
!     BLOCK STRUCTURE
      TYPE(BIEF_OBJ) :: TB
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION C,SL1,CEPS,USTAR,AGGLOK,AGGLOE,TETAK,MASSK,MASSE
!
      INTEGER N,IOPT,DIMGLO
!
!-----------------------------------------------------------------------
!
      INTRINSIC SQRT,MAX
!
!-----------------------------------------------------------------------
!
      DIMGLO=MESH%GLOSEG%DIM1
!
!-----------------------------------------------------------------------
!
!     COMPUTES THE MASS MATRIX AND THE DIFFUSION MATRIX
!
      SL1 = 1.D0/DT
!
!     -----------------------------
!     COMPUTES THE MASS MATRIX
!     -----------------------------
!
      CALL MATRIX(MAK,'M=N     ','MATMAS          ',IELMK,IELMK,
     &            SL1,S,S,S,S,S,S,MESH,MSK,MASKEL)
      CALL MATRIX(MAE,'M=N     ','MATMAS          ',IELME,IELME,
     &            SL1,S,S,S,S,S,S,MESH,MSK,MASKEL)
!
!     MASS-LUMPING TEST
!
      AGGLOK = 1.D0
      AGGLOE = 1.D0
      IF(AGGLOK.GT.0.001D0) THEN
        CALL LUMP(T1,MAK,MESH,AGGLOK)
        CALL OM('M=CM    ', M=MAK, C=1.D0-AGGLOK, MESH=MESH)
        CALL OM('M=M+D   ', M=MAK, D=T1, MESH=MESH)
      ENDIF
      IF(AGGLOE.GT.0.001D0) THEN
        CALL LUMP(T1,MAE,MESH,AGGLOE)
        CALL OM('M=CM    ', M=MAE, C=1.D0-AGGLOE, MESH=MESH)
        CALL OM('M=M+D   ', M=MAE, D=T1, MESH=MESH)
      ENDIF
!
!     --------------------------------------------------
!     CONCATENATES THE MASS MATRIX: IN T3
!     --------------------------------------------------
!
      CALL LUMP(T3,MAK,MESH,DT)
!
!     ---------------------
!     DIFFUSION MATRIX
!     ---------------------
!
      CALL MATRIX(TM1,'M=N     ','MATDIF          ',IELMK,IELMK,
     &            1.D0,S,S,S,VISC,VISC,VISC,MESH,MSK,MASKEL)
!
!***********************************************************************
!
!     EXPLICIT SOURCE TERMS: T1 FOR K, T2 FOR EPSILON                  *
!                                                                      *
!     EXPLICIT TERM FOR K :                                            *
!                                            3                         *
!                               N           U                          *
!                              K             *
!                              --   +  C  * --  +  PROD
!                              DT       K   H
!
!
!     EXPLICIT TERM FOR EPSILON:
!
!                                            4
!                                N          U              N
!                              EP            *           EP
!                              --   +  C  * --  +  C   * -- * PROD
!                              DT       E    2      E1    N
!                                           H            K
!
!
!                     2        2           2
!                  DU       DV     DU   DV           N
!      PROD = ( 2*(--) + 2*(--) + (-- + --)  ) * VISC
!                  DX       DY     DY   DX
!
!
!                           N
!                         EP
!      THE TERM  +  C1  * -- * PROD   IS WRITTEN AS :
!                          N
!                         K
!
!                               N
!                   C1 * CMU * K * PROD / VISC
!
!***********************************************************************
!
!     --------------------------------
!     TAKES ADVECTION INTO ACCOUNT
!     --------------------------------
!
      IF(ICONV.EQ.ADV_CAR) THEN
!
        CALL MATVEC('X=AY    ',SMK,MAK,AKTILD,C,MESH)
        CALL MATVEC('X=AY    ',SME,MAE,EPTILD,C,MESH)
!
      ELSEIF(ICONV.EQ.ADV_SUP) THEN
!
        CALL MATVEC('X=AY    ',SMK,MAK,AKN,C,MESH)
        CALL MATVEC('X=AY    ',SME,MAE,EPN,C,MESH)
!       CENTRED SEMI-IMPLICIT ADVECTION TERM : MATRIX
        CALL MATRIX(CM2,'M=N     ','MATVGR          ',IELMK,IELMK,
     &              1.D0,S,S,S,UCONV,VCONV,VCONV,MESH,MSK,MASKEL)
!       SUPG CONTRIBUTION
        IF(OPTADV_KE.EQ.1) THEN
!         CLASSICAL SUPG
          CALL KSUPG(TE1,TE2,1.D0,UCONV,VCONV,MESH)
          CALL MATRIX(CM2,'M=M+N   ','MASUPG          ',IELMK,IELMK,
     &                1.D0,TE1,TE2,S,UCONV,VCONV,VCONV,
     &                MESH,MSK,MASKEL)
        ELSEIF(OPTADV_KE.EQ.2) THEN
!         MODIFIED SUPG
          CALL MATRIX(CM2,'M=M+N   ','MAUGUG          ',IELMK,IELMK,
     &                0.5D0*DT,S,S,S,UCONV,VCONV,VCONV,
     &                MESH,MSK,MASKEL)
        ENDIF
!       END OF SUPG CONTRIBUTION
!       EXPLICIT RIGHT-HAND SIDES
        TETAK=0.6
        CALL MATVEC( 'X=X+CAY ',SMK,CM2,AKN,TETAK-1.D0,MESH)
        CALL MATVEC( 'X=X+CAY ',SME,CM2,EPN,TETAK-1.D0,MESH)
!       ADDS SUPG MATRIX TO MAK AND MAE
        CALL OM('M=X(M)  ', M=MAK, MESH=MESH)
        CALL OM('M=M+CN  ', M=MAK, N=CM2, C=TETAK, MESH=MESH)
        CALL OM('M=X(M)  ', M=MAE, MESH=MESH)
        CALL OM('M=M+CN  ', M=MAE, N=CM2, C=TETAK, MESH=MESH)
!
      ELSEIF(ICONV.EQ.ADV_LPO.OR.
     &       ICONV.EQ.ADV_NSC.OR.
     &       ICONV.EQ.ADV_PSI     ) THEN
!
        IF(ICONV.EQ.ADV_LPO) IOPT=2
        IF(ICONV.EQ.ADV_NSC) IOPT=2
        IF(ICONV.EQ.ADV_PSI) IOPT=3
        CALL OS('X=0     ',X=SMK)
        CALL OS('X=0     ',X=SME)
!       NO MASS BALANCE WILL BE DONE, SO DUMMY VALUE
        MASSK=0.D0
        MASSE=0.D0
!       PROVISIONAL: SMK AND SME =0 GIVEN FOR FSCEXP (NO TURBULENCE AT SOURCES...)
!       SPECIFIC ARRAYS FOR K AND EPSILON SHOULD BE DONE IN DIFSOU AND TREATED
!       HERE, DEPENDING ON THE ADVECTION SCHEME... AND VALUES OF K AND EPSILON
!       IN SOURCES (CAN WE ASK THIS TO THE USER ? DEDUCE IT FROM A THEORY IN PIPES ?)
!
!       FLBORTRA IS MEANT FOR THE TRACERS BUT ALWAYS EXISTS (THERE IS ONE FOR
!       ALL TRACERS, SO IT CAN BE USED HERE).
!
!                              FSCEXP
        CALL CVTRVF(AKTILD,AKN,SMK  ,H,HN,HPROP,
     &              UCONV,VCONV,DM1,ZCONV,SOLSYS,
!                                SMI YASMI
     &              SMK,SMH,YASMH,S,.FALSE.,
     &              KBOR,MASKTR,MESH,AGGLOK,DT,INFOKE,
     &              MSK,MASKEL,S,MASSK,OPTSOU,
!                                                          YAFLBOR
     &              LIMKEP(1,1),KDIR,KDDL,MESH%NPTFR,FLBOR,.TRUE.,
     &              VOLU2D,V2DPAR,UNSV2D,IOPT,FLBORTRA,MASKPT,
!                     RAIN  PLUIE  TRAIN
     &              .FALSE.,  S ,  0.D0 ,OPTADV_KE,TB,12,AM2,TB2,
     &              NCO_DIST,NSP_DIST,
     &              YAFLULIM,FLULIM%R,YAFLULIMEBE,
     &              FLULIMEBE%R,SLVK,II01,II02,XTMP01)
        CALL CVTRVF(EPTILD,EPN,SME  ,H,HN,HPROP,
     &              UCONV,VCONV,DM1,ZCONV,SOLSYS,
!                                SMI YASMI
     &              SME,SMH,YASMH,S,.FALSE.,
     &              EBOR,MASKTR,MESH,AGGLOE,DT,INFOKE,
     &              MSK,MASKEL,S,MASSE,OPTSOU,
!                                                          YAFLBOR
     &              LIMKEP(1,2),KDIR,KDDL,MESH%NPTFR,FLBOR,.TRUE.,
     &              VOLU2D,V2DPAR,UNSV2D,IOPT,FLBORTRA,MASKPT,
!                     RAIN  PLUIE  TRAIN
     &              .FALSE.,  S ,  0.D0 ,OPTADV_KE,TB,12,AM2,TB2,
     &              NCO_DIST,NSP_DIST,
     &              YAFLULIM,FLULIM%R,YAFLULIMEBE,
     &              FLULIMEBE%R,SLVEP,II01,II02,XTMP01)
        CALL MATVEC('X=AY    ',SMK,MAK,AKTILD,C,MESH)
        CALL MATVEC('X=AY    ',SME,MAE,EPTILD,C,MESH)
!
      ELSEIF(ICONV.EQ.ADV_LPO_TF.OR.
     &       ICONV.EQ.ADV_NSC_TF.OR.
     &       ICONV.EQ.ADV_PSI_TF     ) THEN
!
        IF(ICONV.EQ.ADV_LPO_TF) IOPT=2
        IF(ICONV.EQ.ADV_NSC_TF) IOPT=2
        IF(ICONV.EQ.ADV_PSI_TF) IOPT=3
        CALL OS('X=0     ',X=SMK)
        CALL OS('X=0     ',X=SME)
!       NO MASS BALANCE WILL BE DONE, SO DUMMY VALUE
        MASSK=0.D0
        MASSE=0.D0
!       PROVISIONAL: SMK AND SME =0 GIVEN FOR FSCEXP (NO TURBULENCE AT SOURCES...)
!       SPECIFIC ARRAYS FOR K AND EPSILON SHOULD BE DONE IN DIFSOU AND TREATED
!       HERE, DEPENDING ON THE ADVECTION SCHEME... AND VALUES OF K AND EPSILON
!       IN SOURCES (CAN WE ASK THIS TO THE USER ? DEDUCE IT FROM A THEORY IN PIPES ?)
!
!       FLBORTRA IS MEANT FOR THE TRACERS BUT ALWAYS EXISTS (THERE IS ONE FOR
!       ALL TRACERS, SO IT CAN BE USED HERE).
!
        IF(ICONV.EQ.ADV_LPO_TF.OR.ICONV.EQ.ADV_NSC_TF) THEN
!         THIS IS EQUIVALENT TO TWO SUCCESSIVE CALLS TO CVTRVF_POS
!         FOR U AND V
          IF(TB%N.LT.22) THEN
            WRITE(LU,*) 'SIZE OF TB TOO SMALL IN KEPSIL'
            WRITE(LU,*) 'FOR CALLING CVTRVF_POS_2'
            CALL PLANTE(1)
            STOP
          ENDIF
          CALL CVTRVF_NERD_2(AKTILD,AKN,SMK,EPTILD,EPN,SME,
     &        H,HN,HPROP,UCONV,VCONV,S,S,1,SMK,SME,S,
     &        .FALSE.,S,S,.FALSE.,KBOR,EBOR,MASKTR,MESH,
     &        TB%ADR(13)%P,TB%ADR(14)%P,TB%ADR(15)%P,
     &        TB%ADR(16)%P,TB%ADR(17)%P,TB%ADR(18)%P,
     &        TB%ADR(19)%P,TB%ADR(20)%P,
     &        TB%ADR(22)%P,
     &        DT,INFOKE,MSK,MASKEL,1,
     &        LIMKEP(1,1),LIMKEP(1,2),
!                                         YAFLBOR
     &        KDIR,KDDL,MESH%NPTFR,FLBOR,.TRUE.,
     &        UNSV2D,IOPT,TB%ADR(11)%P,TB%ADR(12)%P,
     &        MESH%GLOSEG%I(       1:  DIMGLO),
     &        MESH%GLOSEG%I(DIMGLO+1:2*DIMGLO),
!                                              PLUIE
     &        MESH%NBOR%I,
     &        .FALSE.,S,0.D0,0.D0,MAXADV)
!
        ELSE
!         SCHEME 15 HAS NOT BEEN DONE FOR 2 VARIABLES, SO 2 CALLS...
!                                     FSCEXP (IF YASMH, HERE GIVEN FALSE)
          IF(TB%N.LT.20) THEN
            WRITE(LU,*) 'SIZE OF TB TOO SMALL IN KEPSIL'
            WRITE(LU,*) 'FOR CALLING CVTRVF_POS_2'
            CALL PLANTE(1)
            STOP
          ENDIF
          CALL CVTRVF_ERIA(AKTILD,AKN,S,H,HN,HPROP,UCONV,VCONV,
     &                     DM1,ZCONV,SOLSYS,SMK,S,.FALSE.,S,.FALSE.,
     &                     KBOR,MASKTR,MESH,
     &                     TB%ADR(13)%P,TB%ADR(14)%P,TB%ADR(15)%P,
     &                     TB%ADR(16)%P,TB%ADR(17)%P,TB%ADR(18)%P,
     &                     TB%ADR(19)%P,TB%ADR(20)%P,
     &                     DT,INFOKE,MSK,MASKEL,1,
     &                     LIMKEP(1,1),
!                                                     YAFLBOR
     &                     KDIR,KDDL,MESH%NPTFR,FLBOR,.TRUE.,
     &                     UNSV2D,IOPT,TB%ADR(11)%P,
!                                       RAIN   PLUIE
     &                     MESH%NBOR%I,.FALSE.,S,0.D0,
     &                     MAXADV,NCO_DIST,OPTADV_KE)
!                                     FSCEXP (IF YASMH, HERE GIVEN FALSE)
          CALL CVTRVF_ERIA(EPTILD,EPN,S,H,HN,HPROP,UCONV,VCONV,
     &                     DM1,ZCONV,SOLSYS,SME,S,.FALSE.,S,.FALSE.,
     &                     EBOR,MASKTR,MESH,
     &                     TB%ADR(13)%P,TB%ADR(14)%P,TB%ADR(15)%P,
     &                     TB%ADR(16)%P,TB%ADR(17)%P,TB%ADR(18)%P,
     &                     TB%ADR(19)%P,TB%ADR(20)%P,
     &                     DT,INFOKE,MSK,MASKEL,1,
     &                     LIMKEP(1,2),
!                                                     YAFLBOR
     &                     KDIR,KDDL,MESH%NPTFR,FLBOR,.TRUE.,
     &                     UNSV2D,IOPT,TB%ADR(11)%P,
     &                     MESH%NBOR%I,.FALSE.,S,0.D0,
     &                     MAXADV,NCO_DIST,OPTADV_KE)
!
        ENDIF
!
        CALL MATVEC('X=AY    ',SMK,MAK,AKTILD,C,MESH)
        CALL MATVEC('X=AY    ',SME,MAE,EPTILD,C,MESH)
!
      ELSE
!
        WRITE(LU,101) ICONV
101     FORMAT(1X,'KEPSIL: UNKNOWN TYPE OF ADVECTION:',1I4)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!     ------------------------------------------------
!     CREATION TERM - BOTTOM FRICTION (P)
!     ------------------------------------------------
!
!     BEWARE : MISSES 1.D0/(0.5D0*CF)**0.75 TO GET TRUE CEPS
!     (TAKEN INTO ACCOUNT AFTERWARD)
!
      CEPS = C2 * SQRT(CMU) / SQRT( ESTAR*SCHMIT )
!
      CALL CPSTVC(SMK,T1)
      CALL CPSTVC(SMK,T2)
      DO N=1,T1%DIM1
        USTAR = SQRT(0.5D0*CF%R(N)*(U%R(N)**2+V%R(N)**2))
!       T1 : PKV TERM OF THE EQUATION FOR K
        T1%R(N)=USTAR**3/MAX(SQRT(0.5D0*CF%R(N))*HN%R(N),1.D-6)
!       LIMITS THE GROWTH OF K DUE TO BOTTOM FRICTION
!       TO 50% PER TIMESTEP
        T1%R(N) = MIN (T1%R(N) , EP%R(N) + 0.5D0*AK%R(N)/DT )
!       T2 : PEV TERM OF THE EQUATION FOR EPSILON
        T2%R(N) = CEPS * USTAR**4 /
     &          MAX(((0.5D0*CF%R(N))**0.75D0)*HN%R(N)**2,1.D-6)
!       LIMITS THE GROWTH OF E TO 50% PER TIMESTEP
        T2%R(N) = MIN(T2%R(N),C2*EP%R(N)**2/MAX(AK%R(N),KMIN)
     &          +0.5D0*EP%R(N)/DT )
      ENDDO
!
      CALL OS('X=XY    ', X=T1 , Y=T3)
      CALL OS('X=X+Y   ', X=SMK, Y=T1)
      CALL OS('X=XY    ', X=T2 , Y=T3)
      CALL OS('X=X+Y   ', X=SME, Y=T2)
!
!     -----------------------------------
!     CREATION TERM - SHEAR
!     -----------------------------------
!
      CALL VECTOR(T1,'=','PRODF           ',IELMK,
     &            1.D0,S,S,S,U,V,S,MESH,MSK,MASKEL)
      CALL OS('X=XY    ' , X=T1  , Y=VISC)
!
!     LIMITS TURBULENCE FOR SHALLOW DEPTHS ( < 2CM )
!
      DO N=1,SMK%DIM1
        IF(HN%R(N).LT.0.02D0) T1%R(N)=0.D0
      ENDDO
!
      CALL OS( 'X=X+Y   ' , X=SMK , Y=T1 )
!
      CALL VECTOR(T2,'=','PRODF           ',IELMK,
     &            CMU*C1,S,S,S,U,V,S,MESH,MSK,MASKEL)
      CALL OS('X=XY    ' , X=T2  , Y=AK)
      CALL OS('X=X+Y   ' , X=SME , Y=T2)
!
!     LIMITS TURBULENCE FOR SHALLOW DEPTHS ( < 2CM )
!
      DO N=1,SMK%DIM1
        SMK%R(N) = SMK%R(N) * (MIN(HN%R(N),0.02D0)/0.02D0)**2
      ENDDO
!
!***********************************************************************
!     IMPLICIT SOURCE TERMS : T1 FOR K , T2 FOR EPSILON                *
!                                                                      *
!     IMPLICIT TERM FOR K :           +      EP(N)/K(N) * K (N+1)      *
!     IMPLICIT TERM FOR EPSILON:      + C2 * EP(N)/K(N) * EP(N+1)      *
!***********************************************************************
!
      CALL OS('X=Y/Z   ',X=T1,Y=EP,Z=AK,IOPT=2,INFINI=0.D0,ZERO=KMIN)
      CALL OS('X=CY    ',X=T2,Y=T1,C=C2 )
!
!     ---------------------------------------------------
!     INTEGRATES THESE SOURCE TERMS IN THE MATRICES
!     ---------------------------------------------------
!
      CALL OS('X=XY    ' , X=T1 , Y=T3)
      CALL OS('X=XY    ' , X=T2 , Y=T3)
!
!     -------------------------------------------
!     ADDS TO THE DIAGONAL OF THE MASS MATRIX
!     -------------------------------------------
!
      CALL OM('M=M+D   ', M=MAK, D=T1, MESH=MESH)
      CALL OM('M=M+D   ', M=MAE, D=T2, MESH=MESH)
!
!***********************************************************************
!
!     COMBINES THE MASS AND DIFFUSION MATRICES
!
!     MAK = MAK + TM1/SIGMAK
!     MAE = MAE + TM1/SIGMAE
!
!***********************************************************************
!
      CALL OM('M=M+CN  ', M=MAK, N=TM1, C=1.D0/SIGMAK, MESH=MESH)
      CALL OM('M=M+CN  ', M=MAE, N=TM1, C=1.D0/SIGMAE, MESH=MESH)
!
!***********************************************************************
!     DIRICHLET TYPE BOUNDARY CONDITIONS
!***********************************************************************
!
      IF(NPTFR.GT.0) THEN
        CALL DIRICH(AK,MAK,SMK,KBOR,LIMKEP(1,1),TB,MESH,KDIR,MSK,MASKPT)
        CALL DIRICH(EP,MAE,SME,EBOR,LIMKEP(1,2),TB,MESH,KDIR,MSK,MASKPT)
      ENDIF
!
!***********************************************************************
!     SOLVES THE TWO OBTAINED SYSTEMS
!***********************************************************************
!
      CALL SOLVE(AK,MAK,SMK,TB,SLVK ,INFOKE,MESH,TM1)
      CALL SOLVE(EP,MAE,SME,TB,SLVEP,INFOKE,MESH,TM1)
!
!***********************************************************************
!     CLIPS SMALL VALUES                                               *
!***********************************************************************
!
      CALL CLIP(AK,0.D0,.TRUE.,KMAX,.FALSE.,0)
      CALL CLIP(EP,EMIN,.TRUE.,EMAX,.FALSE.,0)
!
!***********************************************************************
!
      RETURN
      END
