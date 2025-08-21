!                   **********************
                    SUBROUTINE RECIRC_CALC
!                   **********************
!
!***********************************************************************
! TELEMAC3D
!***********************************************************************
!
!brief    CALCULATE AND APPLY RECIRCULATION OF TRACER FROM
!+        AN INTAKE TO AN OUTFALL (BOTH EITHER POINT OR COASTLINE)
!+
!
!history  T.E. JONES & T. BENSON (HRW)
!+        25/06/19
!+        V9.1
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TELEMAC3D
      USE BIEF
      USE RECIRCULATION_MODULE
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION CUMULATIVE_INFLUX, BND_CONC_SUM
      DOUBLE PRECISION SINK_SCALE,LOCAL_VALUE,CHECK_TSUM
      DOUBLE PRECISION COEFF_PLANE,RECIRC_PT,Q_IN,Q_OUT
      DOUBLE PRECISION, ALLOCATABLE :: RECIRC_TRACER(:)
      INTEGER I,J,K,ITRAC,NP,PTS_COUNTER,IBORD
      DOUBLE PRECISION T3D_TRSCE

      EXTERNAL T3D_TRSCE
!
!-----------------------------------------------------------------------
!
      ALLOCATE(RECIRC_TRACER(NTRAC))
!
      DO I=1,NPLANT
! ----- ZERO THE Q FOR INTAKES AND OUTFALLS
        Q_IN  = 0.D0
        Q_OUT = 0.D0
        IF(N_SINKS(I).GT.0) THEN
!-------- SUM POINT SINK FLOWRATES (NEGATIVE FLOWRATE SO SUBTRACT)
          DO J=1,N_SINKS(I)
            IF(SINK(I,J).GT.0) THEN
              Q_IN = Q_IN-QSCE2(SINK(I,J))
            ELSE
              Q_IN = Q_IN
            ENDIF
          ENDDO
! ------- CHECK SINK DISCHARGE IS NEGATIVE
          IF(Q_IN.LT.0.D0) THEN
            WRITE(LU,*) 'RECIRC_CALC: SINK Q IS POSITIVE'
            CALL PLANTE(1)
            STOP
          ENDIF
          DO ITRAC=1,NTRAC
            CUMULATIVE_INFLUX = 0.D0
            DO J=1,N_SINKS(I)
              SINK_SCALE = 1.D0
              IF(NCSIZE.GT.1) THEN
!  This checks whether sink node is on a partition boundary
!  and therefore in more than one partition
                IF(ISCE(SINK(I,J)).GT.0) THEN
                  LOCAL_VALUE = TA%ADR(ITRAC)%P%R(ISCE(SINK(I,J)))
                ELSE
                  LOCAL_VALUE = 0.D0
                ENDIF
                CHECK_TSUM=P_SUM(LOCAL_VALUE)
                IF(CHECK_TSUM.GT.LOCAL_VALUE) THEN
!-------- SCALE TRACER VALUE IN PRESENT PARTITION ACCORDING TO NUMBER OF PARTITIONS
!-------- WHICH INCLUDE THE CURRENT SINK NODE
                  SINK_SCALE = LOCAL_VALUE/CHECK_TSUM
                ENDIF
              ENDIF
              IF(ISCE(SINK(I,J)).GT.0) THEN
! check that ISCE > 0  i.e. 'sink' is in current domain
                CUMULATIVE_INFLUX = CUMULATIVE_INFLUX
     &   - TA%ADR(ITRAC)%P%R(ISCE(SINK(I,J))+(KSCE(SINK(I,J))-1)*NPOIN2)
     &    *QSCE2(SINK(I,J))*SINK_SCALE ! FOR CONSERVATION
              ENDIF
            ENDDO
            IF(NCSIZE.GT.1) THEN
              CUMULATIVE_INFLUX = P_SUM(CUMULATIVE_INFLUX)
            ENDIF
! --------- FLUX-WEIGHTED AVERAGE
            RECIRC_TRACER(ITRAC) = CUMULATIVE_INFLUX/Q_IN
          ENDDO
        ELSE
          IF(N_LIQBND_IN(I).GT.0) THEN
! --------- COASTLINE INTAKE FLOWRATE (NEGATIVE FLOWRATE SO SUBTRACT)
            DO J=1,N_LIQBND_IN(I)
              Q_IN = Q_IN-DEBIMP(LIQBND_IN(I,J))
            ENDDO
! --------- CHECK SHORELINE INTAKE IS NEGATIVE
            IF(Q_IN.LT.0.D0) THEN
              WRITE(LU,*) 'RECIRC_CALC: SHORE INTAKE Q IS POSITIVE'
              CALL PLANTE(1)
              STOP
            ENDIF
!           LOOP THROUGH TRACERS
            DO ITRAC=1,NTRAC
! ----------- INITIALISE RECIRC_TRACER FOR EACH TRACER
              RECIRC_TRACER(ITRAC) = 0.D0
! ----------- FIND BOUNDARY POINTS FOR THIS INTAKE
              DO J=1,N_LIQBND_IN(I)
! ------------- INITIALISE POINTS COUNTER
                PTS_COUNTER = 0
                BND_CONC_SUM = 0.D0
                DO K=1,NPTFR2
! --------------- INITIALISE RECIRC_PT
                  RECIRC_PT = 0.D0
                  IF(NUMLIQ%I(K).EQ.LIQBND_IN(I,J)) THEN
                    DO NP=1,NPLAN
                      IF(NP.EQ.1) PTS_COUNTER = PTS_COUNTER + 1
                      IF(NP.EQ.1.OR.NP.EQ.NPLAN) THEN
                        COEFF_PLANE = 0.5D0
                      ELSE
                        COEFF_PLANE = 1.D0
                      ENDIF
! ------------------- ACCUMULATION ALONG THE DEPTH FOR ONE POINT
                      RECIRC_PT = RECIRC_PT
     &   + COEFF_PLANE*TA%ADR(ITRAC)%P%R(MESH2D%NBOR%I(K)+(NP-1)*NPOIN2)
                    ENDDO
                  ENDIF
! --------------- DEPTH-AVERAGE FOR ONE POINT
                  RECIRC_PT = RECIRC_PT/DBLE(NPLAN-1)
! --------------- SUM ALONG BOUNDARY
                  BND_CONC_SUM = BND_CONC_SUM + RECIRC_PT
                ENDDO
! ------------- IF PARALLEL THEN SUM ACROSS PARTITIONS
                IF(NCSIZE.GT.1) THEN
                  BND_CONC_SUM = P_SUM(BND_CONC_SUM)
                  PTS_COUNTER = P_SUM(PTS_COUNTER)
                ENDIF
! ------------- STORE CUMULATIVE BOUNDARY FLUX (FOR MASS CONSERVATION)
                IF(PTS_COUNTER.GT.0) THEN
                  RECIRC_TRACER(ITRAC) = RECIRC_TRACER(ITRAC)
     &              - BND_CONC_SUM/PTS_COUNTER*DEBIMP(LIQBND_IN(I,J))
                ENDIF
              ENDDO
! ----------- FINAL FLUX-WEIGHTED AVERAGE RECIRCULATION
              RECIRC_TRACER(ITRAC) = RECIRC_TRACER(ITRAC)/Q_IN
            ENDDO
          ELSE
            WRITE(LU,*) 'ERROR IN RECIRC_CALC'
            STOP
          ENDIF
        ENDIF
!
        IF(N_SOURCES(I).GT.0) THEN
!
! ------- ASSIGN SOURCE TERMS FOR OUTFALL
! ------- DOESN'T WORK IF WE ARE USING BACKGROUND VALUE (E.G. WITH WAQTEL)
!
!-------- SUM POINT SOURCE DISCHARGE
          DO J=1,N_SOURCES(I)
            Q_OUT = Q_OUT+QSCE2(SRC(I,J))
          ENDDO
! ------- CHECK SOURCE DISCHARGE IS POSITIVE
          IF(Q_OUT.LT.0.D0) THEN
            WRITE(LU,*) 'RECIRC_CALC: SOURCE Q IS NEGATIVE'
            CALL PLANTE(1)
            STOP
          ENDIF
!
          DO ITRAC=1,NTRAC
            IF(ITRAC.EQ.IND_S) THEN
              RECIRC_TRACER(ITRAC) = RECIRC_TRACER(ITRAC)*Q_IN/Q_OUT
            ENDIF
!
            DO J=1,N_SOURCES(I)
! ----------- OVERWRITE SOURCE VALUE SET AT START OF TIME LOOP
              TA_SCE%ADR(ITRAC)%P%R(SRC(I,J)) =
     &        T3D_TRSCE(AT,SRC(I,J),ITRAC)
     &      + RECIRC_TRACER(ITRAC)/DILUTION_FACTOR(I)
            ENDDO
          ENDDO
        ELSE
! ------- UPDATE BOUNDARY  CONCENTRATIONS
          IF(N_LIQBND_OUT(I).GT.0) THEN
! --------- COASTLINE OUTFALL FLOW
!           SUM DISCHARGE
            DO J=1,N_LIQBND_OUT(I)
              Q_OUT = Q_OUT+DEBIMP(LIQBND_OUT(I,J))
            ENDDO
! --------- CHECK SHORELINE DISCHARGE IS POSITIVE
            IF(Q_OUT.LT.0.D0) THEN
              WRITE(LU,*) 'RECIRC_CALC: SHORE OUTFALL Q IS NEGATIVE'
              CALL PLANTE(1)
              STOP
            ENDIF
!
!           FIND NODES ON THIS LIQBND
            DO ITRAC=1,NTRAC
! The case for desalination plants where QOUT < QIN
              IF(ITRAC.EQ.IND_S) THEN
                RECIRC_TRACER(ITRAC) = RECIRC_TRACER(ITRAC)*Q_IN/Q_OUT
              ENDIF
!
              DO J=1,N_LIQBND_OUT(I)
                DO K=1,NPTFR2
! ------------- CHECK IF THIS IS THE RELEVANT LIQUID BOUNDARY
                  IF(NUMLIQ%I(K).EQ.LIQBND_OUT(I,J)) THEN
                    DO NP=1,NPLAN
                      IBORD = (NP-1)*NPTFR2+K
! -----------------   UPDATE VALUE SET IN BORD3D
                      TABORL%ADR(ITRAC)%P%R(IBORD) =
     &                TABORL%ADR(ITRAC)%P%R(IBORD)+RECIRC_TRACER(ITRAC)
                    ENDDO
                  ENDIF
                ENDDO
              ENDDO
            ENDDO
          ELSE
            WRITE(LU,*) 'ERROR IN RECIRC_CALC'
            STOP
          ENDIF
        ENDIF
! WRITE RECIRCULATION FOR EACH LISTING PRINTOUT
        IF(INFOGR) THEN
          WRITE(LU,*) 'PLANT     : ', PLANT_NAME(I)
          DO ITRAC=1,NTRAC
            WRITE(LU,*) '  TRACER : ',ITRAC
            WRITE(LU,*) '  RECIRC : ',RECIRC_TRACER(ITRAC)
          ENDDO
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      DEALLOCATE(RECIRC_TRACER)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
