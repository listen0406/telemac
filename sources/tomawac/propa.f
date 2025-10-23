!> @brief ADVECTION STEP.
!!        INTERPOLATES AT THE FOOT OF THE CHARACTERISTICS.
!!
!! @param[in,out] F      WAVE ACTION DENSITY OR VARIANCE DENSITY
!!                       DIRECTIONAL SPECTRUM
!! @param[in]     B      JACOBIAN TO TRANSFORM N(KX,KY) INTO F(FR,TETA)
!! @param[in,out] ELT    NUMBERS OF THE ELEMENTS 2D OF THE
!!                       POINTS TO BE ADVECTED
!! @param[in,out] ETA    NUMBERS OF THE LAYERS OF THE
!!                       POINTS TO BE ADVECTED
!! @param[in,out] FRE    NUMBER OF THE FREQUENCIES OF THE
!!                       POINTS TO BE ADVECTED
!! @param[in]     NPOIN3 NPOIN2*NDIRE
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in,out] NF     NUMBER OF FREQUENCIES
!! @param[in]     COURAN LOGICAL INDICATING IF THERE IS A CURRENT
!! @param[in,out] TRA01  WORK TABLE
      SUBROUTINE PROPA
     &(F,     B,  ELT,    ETA,   FRE,   NPOIN3, NPOIN2,
     & NDIRE, NF, COURAN, TRA01)
!
      USE BIEF
      USE INTERFACE_TOMAWAC, EX_PROPA => PROPA
      USE STREAMLINE, ONLY : POST_INTERP
      USE DECLARATIONS_TELEMAC, ONLY : NAMECODE
      USE DECLARATIONS_TOMAWAC, ONLY : SSHP1, SSHZ, SSHF, T3_01, T3_02,
     &     STSTOT, ITR01, IKLE_EXT, ISUB, MESH3D, UPDATE_CHAR,
     &     DT,TRA39,NSPROP,TSOU, NSADV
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
!
!----------------------------------------------------------------------
!
!     WITH CURRENT ALL FUNCTION MUST BE BUILT BEFORE INTERPOLATION
!     AS ALL FREQUENCIES WILL BE USED TOGETHER
!
      DO ITER =1,NSPROP
        DO ITER2= 1,NSADV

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
!       FINAL COMPUTATION OF F
!
            DO IDIRE=1,NDIRE
              DO I=1,NPOIN2
                I3=I+(IDIRE-1)*NPOIN2
!     MAX(..,0.D0) SEEMS NECESSARY, WHERE F BECOMES < 0 ??
                F(I,IDIRE,IFF)=MAX(T3_02%R(I3)/B(I,IFF),0.D0)
              ENDDO
            ENDDO
!
          ENDDO! iff
        ENDDO !iter nsadv
        !only apply here in case multiply substeps are used.
        !In case only one is used, we don't use it to stay backwards compatible.
        IF (TSOU.AND.NSPROP.GT.1) THEN
          CALL SMALLSCALEBWC(F,NF, NDIRE, NPOIN2, TRA39, DTLOC, .TRUE.)
        ENDIF
      ENDDO!iter nsprop
!
!-----------------------------------------------------------------------
!
      RETURN
      END

