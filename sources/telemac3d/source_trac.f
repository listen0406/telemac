!> @brief PREPARES SOURCE TERMS FOR DIFFUSION OF TRACERS.
!!
!! @param[in]     LT ITERATION NUMBER
      SUBROUTINE SOURCE_TRAC
!
      USE BIEF
      USE DECLARATIONS_TELEMAC,ONLY : COUPLING
      USE DECLARATIONS_TELEMAC3D
      USE METEO_TELEMAC !, ONLY: PATMOS
      USE DECLARATIONS_WAQTEL, ONLY: WAQPROCESS
      USE INTERFACE_WAQTEL
      USE INTERFACE_KHIONE
      USE INTERFACE_TELEMAC3D,EX_SOURCE_TRAC =>SOURCE_TRAC
      USE OBSTACLES, ONLY : GET_OBS_TRACRATE
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!----------------------------------------------------------------------
!
      INTEGER ITRAC
!
!----------------------------------------------------------------------
!
!     SETS SOURCE TERMS TO ZERO
!
      IF(NTRAC.GE.1) THEN
!
        CALL OS( 'X=0     ' , X=S0TA )
        CALL OS( 'X=0     ' , X=S1TA )
!
!       SOURCE TERMS SIMPLY MARKED
!
!       BEWARE, PUT Q INSTEAD OF 0 IN TYPR IF NOT NIL
!
        DO ITRAC=1,NTRAC
          S0TA%ADR(ITRAC)%P%TYPR='0'
          S1TA%ADR(ITRAC)%P%TYPR='0'
        ENDDO
!
!       EXAMPLE OF RADIOACTIVE DECAY E**(-KT) ON FIRST TRACER, HERE C=K
!
!       S1TA%ADR(1)%P%TYPR='Q'
!       CALL OS('X=C     ',X=S1TA%ADR(1)%P,C=1.D0)
!
      ENDIF
!
!***********************************************************************
!     WATER QUALITY COUPLING
!***********************************************************************
      IF(INCLUS(COUPLING,'WAQTEL'))THEN
!
!       ACTIVATE IMPLICIT SOURCE TERMS
!        IF(LT.EQ.1) CALL YASMI_WAQ(YASMI)
!
!       MAIN ROUTINE FOR WATER QUALITY
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALL OF SOURCE_WAQ'
!                     TEXP,TIMP,TN
        CALL SOURCE_WAQ
     &  (NPOIN3,NPOIN2,S0TA,S1TA,TA,HPROP,U,V,CF,
     &   T3_01,T3_02,T3_03,T3_04,T3_05,T3_07,T3_08,
     &   T3_09,T3_10,T3_11,T3_12,T3_13,
     &   T2_01,T2_02,T2_03,T2_04,
     &   PATMOS,3,NPLAN,
     &   MESH2D%LAT%R,MESH2D%LON%R,AT,MARDAT,MARTIM,ZPROP,DT,RHO)
        IF((2*INT(WAQPROCESS/2).EQ.WAQPROCESS).OR.
     &     (5*INT(WAQPROCESS/5).EQ.WAQPROCESS)) THEN
          CALL OS('X=Y     ', X=CSO2, Y=T3_01)
        ENDIF
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM SOURCE_WAQ'
!
      ENDIF
!
!***********************************************************************
!     KHIONE COUPLING
!***********************************************************************
      IF(INCLUS(COUPLING,'KHIONE'))THEN
!
!       MAIN ROUTINE FOR FRAZIL
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALL OF SOURCE_FRAZIL'
!
        CALL SOURCE_FRAZIL
!                  TEXP,TIMP,TN
     &    ( NPOIN2,S0TA,S1TA,TRN,HPROP,U,V,
     &      DT, CF, AK, EP, ITURBH,LT,NPLAN)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM SOURCE_FRAZIL'
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALL OF SOURCE_RAD'
        CALL SOURCE_RAD(NPOIN3,NPOIN2,NPLAN,ZPROP%R,RHO%R,S0TA)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM OF SOURCE_RAD'
!
      ENDIF
!
!***********************************************************************
!     DEALING WITH OSTACLES
!***********************************************************************
      IF(MSKOBS.AND.NTRAC.GT.0) THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'CALL OF GET_OBS_TRACRATE'
        CALL GET_OBS_TRACRATE(S0TA,NPOIN3,DT,INFOGR)
        IF(DEBUG.GT.0) WRITE(LU,*) 'BACK FROM GET_OBS_TRACRATE'
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
