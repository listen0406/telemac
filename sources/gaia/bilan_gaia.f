!                    *********************
                     SUBROUTINE BILAN_GAIA
!                    *********************
!
     &(E,ESOMT,T1,MCUMU,DT,NPTFR,ENTET,NSICLA,NUMLIQ,NFRLIQ,FLBCLA,
     & LT,NIT,NPOIN,VOLU2D,CHARR,SUSP,SLIDE,EVCL_MB,EVCL_MS,MASSTOT,
     & MASS0TOT)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Computes the mass balance of the bed.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     CHARR    Logical, bedload or not
!>@param[in]     DT       Time step
!>@param[in]     E        Bed evolution at a given time step
!>@param[in]     ESOMT    Cumulated bed evolution
!>@param[in]     EVCL_MB  Bedload mass evolution for each sediment class
!>@param[in]     EVCL_MS  Suspension mass evolution for each sediment class
!>@param[in,out] FLBCLA   Block of fluxes at boundary for each class
!>@param[in]     ENTET    If yes : information is printed
!>@param[in]     LT       Current iteration
!>@param[in]     MASSTOT  Total mass per class of sediment
!>@param[in]     MASS0TOT Initial total mass per class of sediment
!>@param[in]     NFRLIQ   Number of liquid boundaries
!>@param[in]     NIT      Number of time steps
!>@param[in]     NPOIN    Number of points
!>@param[in]     NPTFR    Number of boundary nodes
!>@param[in]     NSICLA   Number of size classes for bed materials
!>@param[in]     NUMLIQ   Liquid boundary number of boundary points
!>@param[in]     SLIDE    Logical, sediment slide or not
!>@param[in]     SUSP     Logical, suspension or not
!>@param[in,out] T1       Work bief_obj structure
!>@param[in,out] MCUMU    Mass of sediment entering/leaving the domain
!>@param[in]     VOLU2D   Integral of test functions (not assembled in parallel)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_GAIA, EX_BILAN_GAIA => BILAN_GAIA
      USE DECLARATIONS_GAIA, ONLY : NSICLM,MAXFRO,NUM_ICLA_ISAND,
     &                              AT0,NSAND,NUM_ISAND_ICLA,FLUER,FLUDP
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DSUM
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)          :: NPTFR,NFRLIQ,NSICLA,LT,NIT
      INTEGER, INTENT(IN)          :: NPOIN,NUMLIQ(NPTFR)
      DOUBLE PRECISION, INTENT(IN) :: DT
      LOGICAL, INTENT(IN)          :: ENTET,SUSP,SLIDE,CHARR
      DOUBLE PRECISION, INTENT(INOUT) :: MCUMU
      DOUBLE PRECISION, INTENT(IN)    :: MASSTOT(NSICLA)
      DOUBLE PRECISION, INTENT(IN)    :: MASS0TOT(NSICLA)
!
!-----------------------------------------------------------------------
!
!     VECTOR STRUCTURES
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: E,ESOMT,VOLU2D
      TYPE(BIEF_OBJ), INTENT(IN)    :: EVCL_MB,EVCL_MS
      TYPE(BIEF_OBJ), INTENT(INOUT) :: T1,FLBCLA
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IFRLIQ,IPTFR,ICLA,K
      DOUBLE PRECISION LOST,RELATI,DENOM
      DOUBLE PRECISION RCUMU,FLUXTCLA
      DOUBLE PRECISION MCUMUCLA(NSICLM),RMASCLA(NSICLM)
      DOUBLE PRECISION FLT_BOUND(MAXFRO)
      DOUBLE PRECISION EROSION_FLUX(NSICLM),DEPOSITION_FLUX(NSICLM)
!
!-----------------------------------------------------------------------
!
!     COMPUTES EROSION AND DEPOSITION FLUX PER CLASS EVOLUTION
!     FOR THIS TIME STEP
!     NOTE: EROSION AND DEPOSITION FLUX MUST BE 0 IF THERE IS
!     NO SUSPSENSION
!
      IF(NSICLA.GT.0) THEN
        DO ICLA=1,NSICLA
          EROSION_FLUX(ICLA) = 0.D0
          DEPOSITION_FLUX(ICLA) = 0.D0
        ENDDO
      ENDIF
      IF(NSICLA.GT.0) THEN
        IF (SUSP) THEN
          DO ICLA=1,NSICLA
            DO I=1,NPOIN
              EROSION_FLUX(ICLA) = EROSION_FLUX(ICLA)
     &                     + FLUER%ADR(ICLA)%P%R(I)*VOLU2D%R(I)
            ENDDO
            IF(NCSIZE.GT.1) EROSION_FLUX(ICLA) =
     &                      P_DSUM(EROSION_FLUX(ICLA))
            DO I=1,NPOIN
             DEPOSITION_FLUX(ICLA) = DEPOSITION_FLUX(ICLA)
     &                       + FLUDP%ADR(ICLA)%P%R(I)*VOLU2D%R(I)
            ENDDO
            IF(NCSIZE.GT.1) DEPOSITION_FLUX(ICLA) =
     &                      P_DSUM(DEPOSITION_FLUX(ICLA))
          ENDDO
        ENDIF
      ENDIF
!=======================================================================
!
!     COMPUTES THE INTEGRAL OF EVOLUTION AT THE END (ESOMT)
!     FIXME: THIS MUST BE FIXED
!

      IF(LT.EQ.NIT) THEN
        RCUMU = 0.D0
        DO I=1,NPOIN
          RCUMU=RCUMU+ESOMT%R(I)*VOLU2D%R(I)
        ENDDO
        IF(NCSIZE.GT.1) RCUMU = P_DSUM(RCUMU)
      ENDIF
!
!=======================================================================
!
!
!     PREPARES TERMS FOR BALANCE IN EXTENDED GRANULOMETRY
!
      IF(NSICLA.GT.0) THEN
!
        DO ICLA=1,NSICLA
!
          K = NUM_ICLA_ISAND(ICLA)
!         COMPUTES THE EVOLUTION PER CLASS
!
          RMASCLA(ICLA) = 0.D0
          IF(SUSP.AND.CHARR) THEN
            DO I=1,NPOIN
              RMASCLA(ICLA) = RMASCLA(ICLA)+VOLU2D%R(I)*
     &        (EVCL_MB%ADR(ICLA)%P%R(I) + EVCL_MS%ADR(ICLA)%P%R(I))
            ENDDO
          ELSEIF(SUSP) THEN
            DO I=1,NPOIN
              RMASCLA(ICLA) = RMASCLA(ICLA)
     &                      + EVCL_MS%ADR(ICLA)%P%R(I)*VOLU2D%R(I)
            ENDDO
          ELSEIF(CHARR) THEN
            DO I=1,NPOIN
              RMASCLA(ICLA) = RMASCLA(ICLA)
     &                      + EVCL_MB%ADR(ICLA)%P%R(I)*VOLU2D%R(I)
            ENDDO
          ENDIF
          IF(NCSIZE.GT.1) RMASCLA(ICLA) = P_DSUM(RMASCLA(ICLA))
!
!         COMPUTES THE FREE FLUXES BY CLASS
!
          FLUXTCLA = 0.D0
          IF(NFRLIQ.GT.0.AND.CHARR) THEN
            IF(NPTFR.GT.0) THEN
              DO IPTFR=1,NPTFR
                IFRLIQ = NUMLIQ(IPTFR)
                IF(IFRLIQ.GT.0) THEN
                  FLUXTCLA = FLUXTCLA + FLBCLA%ADR(ICLA)%P%R(IPTFR)
                ENDIF
              ENDDO
            ENDIF
            IF(NCSIZE.GT.1) FLUXTCLA = P_DSUM(FLUXTCLA)
          ENDIF
!
          MCUMUCLA(ICLA) = -FLUXTCLA
        ENDDO
!
      ENDIF
!
!=======================================================================
!
!     FIXME: IF(NESTOR)...
!
!     WRITES OUT THE BALANCE
!
      IF(ENTET) THEN
!
        IF(NSICLA.GT.0) THEN
          DO I=1,NSICLA
!           EROSION AND DEPOSITION FLUX MUST BE 0 I THERE IS
!           NO SUSPSENSION
            LOST = RMASCLA(I)+(-MCUMUCLA(I) + EROSION_FLUX(I)
     &            - DEPOSITION_FLUX(I))*DT
            WRITE(LU,*)
            WRITE(LU,2000)
            WRITE(LU,2001) I
            WRITE(LU,2010) RMASCLA(I)
            WRITE(LU,3031) MCUMUCLA(I)
            WRITE(LU,2112) EROSION_FLUX(I)
            WRITE(LU,2113) DEPOSITION_FLUX(I)
            WRITE(LU,2910) MASSTOT(I)
            WRITE(LU,2033) LOST
!           FIXME: RELATIVE ERROR SEEMS STRANGE
            DENOM = MAX(RMASCLA(I),(MCUMUCLA(I) + EROSION_FLUX(I)
     &                              -DEPOSITION_FLUX(I))*DT)
            IF(DENOM.GT.1.D-8) THEN
              LOST = LOST / DENOM
              WRITE(LU,2240) LOST
            ENDIF
          ENDDO
!
!         FIXME: FINAL GLOBAL BALANCE
!         THIS MUST BE FIXED
!
          IF(LT.EQ.NIT) THEN
!
            WRITE(LU,*)
            WRITE(LU,2150)
            IF(NSICLA.EQ.1) THEN
              WRITE(LU,*)
              LOST = RCUMU-MCUMU
              DENOM = MAX(ABS(RCUMU),ABS(MCUMU))
              IF(DENOM.GT.1.D-8) THEN
                RELATI = LOST / DENOM
                WRITE(LU,2160) RELATI
              ELSE
                RELATI = LOST
                WRITE(LU,2170) RELATI
              ENDIF
              WRITE(LU,*)
              WRITE(LU,2028) MASS0TOT(1)
              WRITE(LU,2029) MASSTOT(1)
              WRITE(LU,2030) RCUMU
              WRITE(LU,2031) MCUMU
              WRITE(LU,2034) LOST
!
            ELSE
!             BALANCE PER CLASS
              DO I=1,NSICLA
                LOST= RMASCLA(I)-MCUMUCLA(I)
                WRITE(LU,*)
                WRITE(LU,2000)
                WRITE(LU,2001) I
                WRITE(LU,2028) MASS0TOT(I)
                WRITE(LU,2910) MASSTOT(I)
                WRITE(LU,3010) RMASCLA(I)
                WRITE(LU,3031) MCUMUCLA(I)
                DENOM = MAX(RMASCLA(I),MCUMUCLA(I))
                IF(DENOM.GT.1.D-8) THEN
                  LOST = LOST / DENOM
                  WRITE(LU,2160) LOST
                ELSE
                  WRITE(LU,2170) LOST
                ENDIF
              ENDDO
!
            ENDIF
          ENDIF
        ENDIF ! ENDIF NSICLA
!
      ENDIF ! ENDIF ENTET
!
2000  FORMAT(20X,'GAIA MASS-BALANCE OF SEDIMENTS: ')
2001  FORMAT(5X,'SEDIMENT CLASS NUMER      = ',1I8)
2010  FORMAT(5X,'TOTAL BED EVOLUTIONS      = ',G16.7,'  ( KG )')
2028  FORMAT(5X,'INITIAL MASS                    = ',G16.7,'  ( KG )')
2029  FORMAT(5X,'FINAL MASS                      = ',G16.7,'  ( KG )')
2030  FORMAT(5X,'SUM OF THE CUMULATED EVOLUTIONS = ',G16.7)
2031  FORMAT(5X,'MASS THAT ENTERED THE DOMAIN    = ',G16.7,'  ( KG )'
     &         ,'  ( IF <0 EXIT )')
2033  FORMAT(5X,'LOST MASS                 = ',G16.7,'  ( KG )')
2034  FORMAT(5X,'TOTAL LOST MASS                 = ',G16.7,'  ( KG )')
2110  FORMAT(5X,'BOUNDARY ',1I3,' BEDLOAD FLUX = ',G16.7,
     &          '  ( KG/S  >0 = ENTERING )')
2111  FORMAT(5X,'TOTAL        BEDLOAD FLUX = ',G16.7,
     &          '  ( KG/S  >0 = ENTERING )')
2112  FORMAT(5X,'EROSION FLUX              = ',G16.7,
     &          '  ( KG/S )')
2113  FORMAT(5X,'DEPOSITION FLUX           = ',G16.7,
     &          '  ( KG/S )')
2150  FORMAT(20X,'FINAL MASS-BALANCE OF SEDIMENTS: ')
2160  FORMAT(/,5X,'RELATIVE ERROR CUMULATED ON MASS = ',G16.7)
2170  FORMAT(/,5X,'ABSOLUTE ERROR CUMULATED ON MASS = ',G16.7)
2240  FORMAT(5X,'RELATIVE ERROR IN MASS    = ',G16.7)
2910  FORMAT(5X,'TOTAL MASS                = ',G16.7,'  ( KG )')
3010  FORMAT(5X,'SUM OF MASS EVOLUTIONS FOR THIS CLASS= ',G16.7)
3031  FORMAT(5X,'BOUNDARIES BEDLOAD FLUX   = '
     &       ,G16.7,'  ( KG/S  >0 = ENTERING )')
!
!-----------------------------------------------------------------------
!
        RETURN
        END
