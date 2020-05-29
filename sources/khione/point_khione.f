!                    ***********************
                     SUBROUTINE POINT_KHIONE
!                    ***********************
!
     &( MESH,IELMX )
!
!***********************************************************************
! KHIONE   V7P3
!***********************************************************************
!
!brief    Memory allocation of structures, aliases, blocks...
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_KHIONE
!      USE DECLARATIONS_WAQTEL, ONLY: TDEW,VISBI
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER,         INTENT(IN) :: IELMX
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER NTR,I,J
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     THERMAL BUDGET
!
      CALL BIEF_ALLVEC(1,PHCL,  'PHCL  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHRI,  'PHRI  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHPS,  'PHPS  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHIB,  'PHIB  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHIE,  'PHIE  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHIH,  'PHIH  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHIP,  'PHIP  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,PHIW,  'PHIW  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,SUMPH, 'SUMPH ',IELMX,1,1,MESH)
!
!     ICE CONCENTRATION AS COMPUTED FROM SURFACE ICE PARTICLES
!
      CALL BIEF_ALLVEC(1,ANFEM , 'COVFC ',IELMX,1,1,MESH)
!
!     ICE COVER DEFINITION - REQUIRED FOR A RESTART
!
      CALL BIEF_ALLVEC(1,THETA0, 'COVTH0',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,THETA1, 'COVTH1',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,BETA1 , 'COVBT1',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,VBB   , 'COVVBB',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,THIFEM, 'COVTHT',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,THIFEMS,'COVTHS',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,THIFEMF,'COVTHF',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,HUN   , 'COVHUN',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,TMELT , 'TMELT ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,ICESTR, 'ICESTR',IELMX,1,1,MESH)
!
!     ICE CHARACTERISATION
!
      CALL BIEF_ALLVEC(3,ICETYPE,'ITYPE ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(3,ICETYPEP,'ITYPEP',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(3,ICELOC ,'ILOC  ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(3,IT1,    'IT1   ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(3,IT2,    'IT2   ',IELMX,1,1,MESH)
!
!-----------------------------------------------------------------------
!
!     WORKING ARRAYS
!
      NTR = 6
!
!     ALLOCATES NTR WORKING ARRAYS
!     TB WILL CONTAIN ARRAYS T1,T2,...
!
      CALL ALLBLO(TB ,'TB    ')
      CALL BIEF_ALLVEC_IN_BLOCK(TB,NTR,1,'TB    ',IELMX,1,2,MESH)
!
!     ALIAS FOR THE WORKING ARRAYS OF THE BLOCK: TB
!
!     FIRST 2 REQUIRED FOR THE CALL TO WRITE_MESH WITHIN OUTPUT_KHIONE
      T1 =>TB%ADR( 1)%P
      T2 =>TB%ADR( 2)%P
!
!     THESE 4 ARE USED TO COMPUTE VARIOUS ICE COVER ELEVATION
      T3 =>TB%ADR( 3)%P
      T4 =>TB%ADR( 4)%P
      T5 =>TB%ADR( 5)%P
      T6 =>TB%ADR( 6)%P
!
!-----------------------------------------------------------------------
!
!     ALLOCATE THE BLOCK WHICH CONNECTS A VARIABLE NAME TO ITS ARRAY
!     FOR GRAPHICAL OUTPUT
!
      CALL ALLBLO(VARSOR ,'VARSOR')
!
!     THERMAL BUDGET
!
! 01  SOLAR RADIATION UNDER CLEAR SKY
      CALL ADDBLO(VARSOR,PHCL)
! 02  SOLAR RADIATION UNDER CLOUDY SKY
      CALL ADDBLO(VARSOR,PHRI)
! 03  NET SOLAR RADIATION AFTER REFLECTION
      CALL ADDBLO(VARSOR,PHPS)
! 04  EFFECTIVE BACK RADIATION
      CALL ADDBLO(VARSOR,PHIB)
! 05  EVAPORATION HEAT FLUX
      CALL ADDBLO(VARSOR,PHIE)
! 06  CONDUCTIVITY HEAT FLUX
      CALL ADDBLO(VARSOR,PHIH)
! 07  PRECIPITATION HEAT FLUX
      CALL ADDBLO(VARSOR,PHIP)
!
!     ICE SHEET COVER
!
! 08  PROBABILITY OF FRAZIL DEPOSITION - OPEN WATER
      CALL ADDBLO(VARSOR,THETA0)
! 09  PROBABILITY OF FRAZIL DEPOSITION - ICE COVER
      CALL ADDBLO(VARSOR,THETA1)
! 10  RATE OF REENTRAINMENT OF SURFACE PER UNIT AREA
      CALL ADDBLO(VARSOR,BETA1)
! 11  SETTLING VELOCITY OF FRAZIL ICE IN THE TURBULENT FLOW
      CALL ADDBLO(VARSOR,VBB)
! 12  ICE CONCENTRATION AS COMPUTED FROM SURFACE ICE PARTICLES
      CALL ADDBLO(VARSOR,ANFEM)
! 13  SOLID ICE THICKNESS
      CALL ADDBLO(VARSOR,THIFEMS)
! 14  FRAZIL ICE THICKNESS
      CALL ADDBLO(VARSOR,THIFEMF)
! 15  UNDERCOVER ICE THICKNESS
      CALL ADDBLO(VARSOR,HUN)
! 16  COMPUTED ELEVATIONS WITHIN PRERES_KHIONE (WATER AND ICE COVER)
!     EQUIVALENT SURFACE ELEVATION
      CALL ADDBLO(VARSOR,T3)
! 17  TOP OF THE ICE COVER
      CALL ADDBLO(VARSOR,T4)
! 18  BOTTOM OF THE ICE COVER (ALSO THE FREE SURFACE))
      CALL ADDBLO(VARSOR,T5)
! 19  TOTAL ICE THICKNESS
      CALL ADDBLO(VARSOR,THIFEM)
! 20  ICE CHARACTERISATION
      CALL ADDBLO(VARSOR,ICETYPE)
!
!-----------------------------------------------------------------------
!
!     DIFFERENTIATED VARIABLES
!
      IF( NADVAR.GT.0 ) THEN
        J = VARSOR%N + 1
        CALL ALLBLO(ADVAR ,'ADVAR ')
        CALL BIEF_ALLVEC_IN_BLOCK(ADVAR,NADVAR,1,'AD    ',IELMX,
     &                            1,2,MESH)
        DO I = 1,NADVAR
          CALL AD_GET_KHIONE(I,ADVAR%ADR(I)%P)
!
          IF( J.GT.MAXVAR ) THEN
            IF(LNG.EQ.1) THEN
              WRITE(LU,*) 'POINT : TROP DE DERIVEES A IMPRIMER'
            ENDIF
            IF(LNG.EQ.2) THEN
              WRITE(LU,*) 'POINT : TOO MANY DERIVATIVES TO PRINT OUT'
            ENDIF
            CALL PLANTE(1)
            STOP
          ENDIF
!
          IF( SORLEO(J).OR.SORIMP(J) ) THEN
            CALL ADDBLO(VARSOR,ADVAR%ADR(I)%P)
            J = J + 1
          ENDIF
!
        ENDDO
      ENDIF
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL BIEF_ALLVEC(1,VZ   ,'VZ    ',IELMX,1,1,MESH)
      CALL BIEF_ALLVEC(1,TCR , 'TCR   ',IELMX,1,1,MESH)
!
!***********************************************************************
!
!-----------------------------------------------------------------------
!
      RETURN
      END
