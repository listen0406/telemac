!                    ******************
                     SUBROUTINE CONDICE
!                    ******************
!
     &( NPOIN,H,RECORD,AT,LISTIN )
!
!***********************************************************************
! KHIONE   V7P3
!***********************************************************************
!
!brief    INITIALISES THE PHYSICAL PARAMETERS FOR ICE.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| NUMBER OF POINT IN THE GEOMETRY MESH
!| RECORD         |-->| TIME STEP OF THE DATASET
!| AT             |<->| TIME OF THE DATASET
!| LISTIN         |-->| IF YES, INFORMATIONS PRINTED ON LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_KHIONE
      USE FREEZEUP_KHIONE, ONLY : MELTING_POINT
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL         , INTENT(IN)    :: LISTIN
      INTEGER         , INTENT(IN)    :: NPOIN
      INTEGER         , INTENT(INOUT) :: RECORD
      DOUBLE PRECISION, INTENT(INOUT) :: AT
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: H
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER TROUVE(MAXVAR), I
      TROUVE = 0
!
!-----------------------------------------------------------------------
!
!   ATMOSPHERIC HEAT FLUXES
!
!     PHCL: SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLEAR SKY
      CALL OS('X=C     ', X=PHCL, C=0.D0 )
!     PHRI: SOLAR RAD (FLUX) REACHING SURFACE, UNDER CLOUDY SKY
      CALL OS('X=C     ', X=PHRI, C=0.D0 )
!     PHPS: NET SOLAR RAD (FLUX) AFTER REFLECTION
      CALL OS('X=C     ', X=PHPS, C=0.D0 )
!     PHIB: EFFECTIVE BACK RADIATION (OPEN WATER OR ICE)
      CALL OS('X=C     ', X=PHIB, C=0.D0 )
!     PHIE: EVAPORATIVE HEAT TRANSFER
      CALL OS('X=C     ', X=PHIE, C=0.D0 )
!     PHIH: CONVECTIVE HEAT TRANSFER
      CALL OS('X=C     ', X=PHIH, C=0.D0 )
!     PHIP: HEAT TRANSFER DUE TO PRECIPITATION
      CALL OS('X=C     ', X=PHIP, C=0.D0 )
!     PHIW: HEAT TRANSFER BETWEEN WATER AND ICE
      CALL OS('X=C     ', X=PHIW, C=0.D0 )
!     SUMPH: NET SUM OF ALL THERMAL FLUXES
      CALL OS('X=C     ', X=SUMPH, C=0.D0 )
!
!-----------------------------------------------------------------------
!
!   ICE COVER
!
!     PROBABILITY OF FRAZIL DEPOSITION - OPEN WATER
      CALL OS('X=C     ', X=THETA0, C=0.D0 )
!     PROBABILITY OF FRAZIL DEPOSITION - ICE COVER
      CALL OS('X=C     ', X=THETA1, C=0.D0 )
!     RATE OF REENTRAINMENT OF SURFACE PER UNIT AREA
      CALL OS('X=C     ', X=BETA1, C=0.D0 )
!     SETTLING VELOCITY OF FRAZIL ICE IN THE TURBULENT FLOW
      CALL OS('X=C     ', X=VBB, C=0.D0 )
!
!     MORE ICE THAN WATER AT SURFACE IF ANFEM(I) > 0.5
      CALL OS('X=C     ', X=ANFEM, C=0.D0 )
!     TOTAL ICE THICKNESS
      CALL OS('X=C     ', X=THIFEM, C=0.D0 )
!     SOLID ICE THICKNESS
      CALL OS('X=C     ', X=THIFEMS, C=0.D0 )
!     FRAZIL ICE THICKNESS
      CALL OS('X=C     ', X=THIFEMF, C=0.D0 )
!     DYNAMIC ICE GROWTH AREA AS A FRACTION OF THE NODE AREA
      CALL OS('X=C     ', X=DWB, C=0.D0 )
!
!     UNDERCOVER ICE THICKNESS
      CALL OS('X=C     ', X=HUN, C=0.D0 )
!
!     ICE VELOCITY COMPONENTS
      CALL OS('X=C     ', X=U_ICE, C=0.D0 )
      CALL OS('X=C     ', X=V_ICE, C=0.D0 )
      CALL OS('X=C     ', X=H_ICE, C=0.D0 )
!
      CALL OS('X=C     ', X=TIWX, C=0.D0 )
      CALL OS('X=C     ', X=TIWY, C=0.D0 )
      CALL OS('X=C     ', X=ICESTR, C=FICE )
!
!     VERTICAL TURBULENT INTENSITY
      CALL OS('X=C     ', X=VZ, C=0.D0 )
!
!     FREEZING POINT OF WATER ( 0.oC BY DEFAULT )
      CALL OS('X=C     ', X=TMELT, C=CST_TMELT )

!-----------------------------------------------------------------------
!
!   STATIC ICE COVER
!
!
!-----------------------------------------------------------------------
!
!***********************************************************************
!
        CALL OS('X=C     ', X=XFEM, C=0.D0 )
        CALL OS('X=C     ', X=YFEM, C=0.D0 )
        CALL OS('X=C     ', X=GAMC, C=0.D0 )
        CALL OS('X=C     ', X=GAMA, C=0.D0 )
        CALL OS('X=C     ', X=HTW, C=0.D0 )
        CALL OS('X=C     ', X=ZWI, C=0.D0 )
!        CALL OS('X=C     ', X=VB, C=0.D0 )
        CALL OS('X=C     ', X=DTHIFEM, C=0.D0 )
        CALL OS('X=C     ', X=UICE, C=0.D0 )
        CALL OS('X=C     ', X=VICE, C=0.D0 )
        CALL OS('X=C     ', X=UQX, C=0.D0 )
        CALL OS('X=C     ', X=UQY, C=0.D0 )
        CALL OS('X=C     ', X=QX, C=0.D0 )
        CALL OS('X=C     ', X=QY, C=0.D0 )
        CALL OS('X=C     ', X=TMICE, C=0.D0 )
        CALL OS('X=C     ', X=CNIEND, C=0.D0 )
        CALL OS('X=C     ', X=ETA, C=0.D0 )
        CALL OS('X=C     ', X=ETAB, C=0.D0 )
        CALL OS('X=C     ', X=ZWAT, C=0.D0 )
        CALL OS('X=C     ', X=ZICE, C=0.D0 )
        CALL OS('X=C     ', X=HBED, C=0.D0 )
        CALL OS('X=C     ', X=HICE, C=0.D0 )
        CALL OS('X=C     ', X=TISFEM, C=0.D0 )
        CALL OS('X=C     ', X=TIPFEM, C=0.D0 )
!        CALL OS('X=C     ', X=THUN, C=0.D0 )
        CALL OS('X=C     ', X=UNQIC0, C=0.D0 )
        CALL OS('X=C     ', X=UNQIC, C=0.D0 )
        CALL OS('X=C     ', X=UNQP0, C=0.D0 )
        CALL OS('X=C     ', X=UNQP, C=0.D0 )
        CALL OS('X=C     ', X=UNFORML, C=0.D0 )
        CALL OS('X=C     ', X=UNUXP, C=0.D0 )
        CALL OS('X=C     ', X=UNUYP, C=0.D0 )
        CALL OS('X=C     ', X=UNFS, C=0.D0 )
        CALL OS('X=C     ', X=UNVP, C=0.D0 )
        CALL OS('X=C     ', X=TIOUT, C=0.D0 )
        CALL OS('X=C     ', X=TISP, C=0.D0 )
        CALL OS('X=C     ', X=TIPP, C=0.D0 )
        CALL OS('X=C     ', X=DHIOUT, C=0.D0 )
        CALL OS('X=C     ', X=TIWX, C=0.D0 )
        CALL OS('X=C     ', X=TIWY, C=0.D0 )
        CALL OS('X=C     ', X=ALAFAN, C=0.D0 )
!        CALL OS('X=C     ', X=IRDIV, C=0.D0 )

        DO I = 1,MAXPAR
          NPOUT%I(I) = 0
          NPARELM%I(I) = 0
          IDELTA%I(I) = 0
        ENDDO

      DO I = 1, NPOIN
        ISBORDER%I(I) = 0
        ISBANK%I(I) = 0
        IFUND%I(I) = 0
        JAMFEM%I(I) = 0
        ICEREGION%I(I) = 0
        LIFCG%I(I) = 0
      ENDDO
!
!-----------------------------------------------------------------------
!
!     PREVIOUS ICE COVER COMPUTATION FILE
!
      IF( ICE_FILES(ICECOV)%NAME.NE.' ' ) THEN
        CALL READ_DATASET(ICE_FILES(ICECOV)%FMT,ICE_FILES(ICECOV)%LU,
     &    VARSOR,NPOIN,RECORD,AT,TEXTPR,TROUVE,
     &    ALIRE,LISTIN,RECORD.EQ.0,MAXVAR)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     INITIALISE ICE CHARACTERISATION (PRIME INTEGER)
      IF( TROUVE(21).EQ.1 ) THEN
        DO I = 1,NPOIN
          ICETYPE%I(I) = INT( ICETYPE%R(I)+1.D-3 )
        ENDDO
      ELSE
        ICETYPE%I = 1
      ENDIF
!
!-----------------------------------------------------------------------
!
!     ADJUST INITIAL WATER DEPTH AS A RESULT OF ICE COVER
!
      CALL OS('X=X+CY  ', X=H, Y=THIFEMS, C=-RHO_ICE/RO0 )
      CALL OS('X=X+CY  ', X=H, Y=THIFEMF, C=-RHO_ICE/RO0 )
!
!     ADJUST INITIAL VELOCITY COMPONENTS AS A RESULT OF ICE COVER ?
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE
