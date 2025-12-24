      MODULE SPECTRE

!!
!> @brief    HARMONIC ANALYSIS OF TIDE WAVES USING LEAST-SQUARE
!!                FITTING METHOD.
!!
!!reference  "SIMULATION DES COURANTS DE MAREE EN MANCHE ET PROCHE ATLANTIQUE",
!!                       EDF REPORT, J. M. JANIN ET. AL., PP 40-41.
!

!----------------------------------------------------------------------
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_MIN,P_MAX

      IMPLICIT NONE
      
      INTRINSIC COS,SIN,MOD,ATAN2

      LOGICAL :: USE_SPECTRE
      DOUBLE PRECISION :: DT
      INTEGER :: M,NPERIAF,ITIME,NTAF
      INTEGER, ALLOCATABLE :: AFBGN(:),AFEND(:)
      INTEGER :: NVARCUM(2)   = 0
      INTEGER :: IVARSTART(2) = 0
      INTEGER :: NCALL = 0
      DOUBLE PRECISION, ALLOCATABLE :: AM(:,:),BM(:,:),HA(:),
     & CFX(:),CFY(:)
      TYPE (BIEF_OBJ) :: AMPL, PHAS

      DOUBLE PRECISION, PARAMETER :: PI = 4.D0 * ATAN( 1.D0 )
      !IF THE MAXIMUM IS CHANGED, THE VARIABLE NAME ALSO NEEDS TO CHANGE
      INTEGER, PARAMETER :: MAX_PERIAF = 500
      LOGICAL :: FIRST_CALL = .TRUE.

      SAVE
      PRIVATE

      PUBLIC  :: SPECTRE_INIT,SPECTRE_CALC,SPECTRE_END,SPECTRE_POINT 

      CONTAINS

!> @brief    INITIALIZATION OF THE CALCULATION
!! @param[in] TAFBIN     START AND END TIME OF THE ANALYSIS
!! @param[in] NTAF_IN    NUMBER OF ANALYSIS PERIODS
!! @param[in] AT         CURRENT TIME
!! @param[in] DT_IN      TIME STEP
!! @param[in] NPERIAF_IN THE NUMBER OF FOURIER PERIODS
!! @param[in] MESH       THE MESH
!! @param[in] IELM       THE ELEMENT TYPE
!! @param[in] CALLID     THE NUMBER OF THE CALL
!! @param[in] FILE       THE FILE TO WRITE TO
!! @param[in] TEXTE      LIST OF VARIABLE NAMES
!! @param[in] SORSPE     MASK WHICH VARIABLES TO OUTPUT
!! @param[in] MAXVAR     MAXIMUM NUMBER OF OUTPUT VARIABLES
!! @param[in] MARDAT     THE DATE
!! @param[in] MARTIM     THE TIME
!! @param[in] NPLAN      NUMBER OF VERTICAL NODES
!! @param[in] NVARTOT    NUMBER OF VARIABLES TO ANALYSE


      SUBROUTINE SPECTRE_INIT
     &       (TAFBIN,NTAF_IN,AT,DT_IN,NPERIAF_IN,MESH,IELM,CALLID,
     &        FILE,TEXTE,SORSPE,MAXVAR,MARDAT,MARTIM,NPLAN,NVARTOT)

      IMPLICIT NONE

      INTEGER,          INTENT(IN)  :: NPERIAF_IN, IELM,NTAF_IN
      DOUBLE PRECISION, INTENT(IN)  :: TAFBIN(NTAF_IN+1),AT,DT_IN
      TYPE (BIEF_MESH), INTENT(IN)  :: MESH
      INTEGER, INTENT(IN)  :: CALLID,NVARTOT
      TYPE(BIEF_FILE), INTENT(IN)   :: FILE
      CHARACTER(LEN=32), INTENT(IN) :: TEXTE(MAXVAR)
      LOGICAL, INTENT(IN) :: SORSPE(MAXVAR)
      INTEGER, INTENT(IN) :: MARDAT(3),MARTIM(3),MAXVAR,NPLAN
      

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTEGER NVAR,IVAR,IERR,NPOIN,ISTART

!
!-----------------------------------------------------------------------
!
      USE_SPECTRE = (NPERIAF_IN.GT.0) .AND.(NVARTOT.GT.0)
      NPERIAF = NPERIAF_IN
      IF (.NOT.USE_SPECTRE) RETURN

      NVAR=COUNT(SORSPE)
      NTAF=NTAF_IN
      !SAVE NUMBER OF VARIABLES
      IF (CALLID.GT.1) THEN
        NVARCUM(CALLID)   = NVAR+NVARCUM(CALLID-1)
        IVARSTART(CALLID) = NVARCUM(CALLID-1)
      ELSE
        IVARSTART(CALLID) = 0
        NVARCUM(CALLID)   = NVAR
      ENDIF
      NCALL=NCALL+1
      !THIS WILL GIVE AN UNIQUE ID

      IF (NPERIAF.GT.MAX_PERIAF) THEN
        WRITE(LU,*) 'TOO MANY PERIODS FOR SPECTRAL ANALYSIS ',
     &    NPERIAF, '; MUST BE BELOW ', MAX_PERIAF
        CALL PLANTE(1)
      ENDIF
      DT      = DT_IN
      !DETERMINATION OF THE PERIODS
      NPOIN = MESH%NPOIN
      
      IF (FIRST_CALL) THEN
        ALLOCATE(AFBGN(NTAF),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::AFBGN')
        ALLOCATE(AFEND(NTAF),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::AFEND')        
        DO ITIME=1,NTAF
          AFBGN(ITIME)=MAX(INT((TAFBIN(ITIME)-AT)/DT +1.D-6),1)
          AFEND(ITIME)=INT((TAFBIN(ITIME+1)-AT)/DT +1.D-6)
          IF(AFEND(ITIME).LE.AFBGN(ITIME)) THEN
            WRITE(LU,*)
            WRITE(LU,*) 'TIME RANGE FOR FOURIER ANALYSIS'
            WRITE(LU,*) 'PERIOD ',ITIME, ' IS FROM ' 
            WRITE(LU,*)  TAFBIN(ITIME),' TO ', TAFBIN(ITIME+1), 'S'
            WRITE(LU,*) 'CHECK THIS KEY-WORD'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDDO
        ITIME = 1
        !ALLOCATION OF TABLES
        ALLOCATE(CFX(NPERIAF),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::CFX')
        ALLOCATE(CFY(NPERIAF),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::CFY')
        ALLOCATE(AM(2*NPERIAF+1,2*NPERIAF+1),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::AM')
        ALLOCATE(BM(2*NPERIAF+1,2*NPERIAF+1),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::BM')
        ALLOCATE(HA(2*NPERIAF+1),STAT=IERR)
        CALL CHECK_ALLOCATE(IERR,'SPECTRE::HA')
  
!       ALLOCATION OF AMPLITUDE AND PHASE
        CALL ALLBLO(AMPL,'AMPL  ')
        CALL ALLBLO(PHAS,'PHAS  ')
        CALL ALLBLO_IN_BLOCK(AMPL, NVARTOT, 'AMPLBL')
        CALL ALLBLO_IN_BLOCK(PHAS, NVARTOT, 'AMPLBL')
        FIRST_CALL = .FALSE.
      ENDIF

      ISTART = IVARSTART(CALLID)
      DO IVAR=ISTART+1,ISTART+NVAR
        CALL BIEF_ALLVEC_IN_BLOCK(AMPL%ADR(IVAR)%P,NPERIAF+1,1,
     &                            'AMPL  ',IELM,1,2,MESH)
        CALL BIEF_ALLVEC_IN_BLOCK(PHAS%ADR(IVAR)%P,NPERIAF,1,
     &                            'PHAS  ',IELM,1,2,MESH)
      ENDDO
      !INITIALISES TO ZERO AT THE FIRST CALL
      CALL SPECTRE_RESET(CALLID,NPERIAF,NPOIN,NVAR)
      AM = 0.D0
      M = AFEND(ITIME)-AFBGN(ITIME)+1 
      
      !WRITE OUT THE FILE
      CALL SPECTRE_WRITE_INIT(MESH,FILE,NPERIAF,TEXTE,SORSPE,MAXVAR,
     &       MARDAT,MARTIM,NPLAN,CALLID)

      RETURN

      END

!> @brief  RESET PARAMETERS AFTER A SPECTRAL ANALYSIS PERIOD
!! @param[in] CALLID     THE NUMBER OF THE CALL
!! @param[in] NPERIAF    NUMBER OF PERIODS IN FOURIER ANALYSIS
!! @param[in] NPOIN      NUMBER OF POINTS
!! @param[in] NVAR       NUMBER OF VARIABLES

      SUBROUTINE SPECTRE_RESET
     &       (CALLID,NPERIAF,NPOIN,NVAR)

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IMPLICIT NONE

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      INTEGER,INTENT(IN) :: CALLID,NPERIAF,NPOIN,NVAR
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      INTEGER ISTART,IVAR,I,J 
!
!-----------------------------------------------------------------------
!
      ISTART = IVARSTART(CALLID)
      DO IVAR=ISTART+1,ISTART+NVAR
!      INITIALISES TO ZERO AT THE FIRST CALL
        DO I = 1,NPERIAF
          DO J = 1,NPOIN
            AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) = 0.D0
            PHAS%ADR(IVAR)%P%ADR(I)%P%R(J) = 0.D0
          ENDDO
        ENDDO
        !EXTRA VARIABLE FOR CALCULATING THE AVERAGE
        DO J = 1,NPOIN
          AMPL%ADR(IVAR)%P%ADR(NPERIAF+1)%P%R(J) = 0.D0
        ENDDO
      ENDDO
      
      RETURN

      END SUBROUTINE

!
!> @brief    HARMONIC ANALYSIS OF TIDE WAVES USING LEAST-SQUARE
!            FITTING METHOD.
!! @param[in] LT         CURRENT TIME STEP
!! @param[in] AT         CURRENT TIME
!! @param[in] NPOIN      NUMBER OF POINTS
!! @param[in] NVAR       NUMBER OF VARIABLES
!! @param[in] SORSPE     MASK WHICH VARIABLES TO OUTPUT
!! @param[in] ALLVAR     VARIABLES TO USE IN FOURIER ANALYSIS
!! @param[in] PERIAF     PERIODS IN FOURIER ANALYSIS
!! @param[in] CALL_IN    THE NUMBER OF THE CALL
!! @param[in] FILE       THE FILE TO WRITE TO
!! @param[in] TEXTE      LIST OF VARIABLE NAMES
 
      SUBROUTINE SPECTRE_CALC
     &     (LT,AT,NPOIN,SORSPE,MAXVAR,ALLVAR,PERIAF,CALL_IN,TEXTE,FILE)

!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
      USE BIEF

      IMPLICIT NONE

      INTEGER,          INTENT(IN) :: LT,NPOIN,MAXVAR
      INTEGER,OPTIONAL, INTENT(IN) :: CALL_IN
      LOGICAL,          INTENT(IN) :: SORSPE(MAXVAR)
      DOUBLE PRECISION, INTENT(IN) :: AT,PERIAF(NPERIAF)
      TYPE(BIEF_OBJ) ,  INTENT(IN) :: ALLVAR
      TYPE(BIEF_FILE),  INTENT(IN) :: FILE
      CHARACTER(LEN=32),INTENT(IN) :: TEXTE(MAXVAR)      

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
      DOUBLE PRECISION A
      INTEGER I,J,K,N,IVAR,ITMP,NVAR,CALLID,ISTART
!
!-----------------------------------------------------------------------
!
      IF (.NOT.USE_SPECTRE) RETURN
      IF (ITIME.GT.NTAF) RETURN
      NVAR = COUNT(SORSPE)
      IF (NVAR.EQ.0) RETURN

      IF (PRESENT(CALL_IN))THEN
        CALLID = CALL_IN
      ELSE
        CALLID = 1
      ENDIF
      ISTART = IVARSTART(CALLID)

!     UPDATE THE DATA ARRAYS

      IF(LT.GE.AFBGN(ITIME).AND.LT.LE.AFEND(ITIME)) THEN
        DO I=1,NPERIAF
          A=2.D0*PI*MOD(AT/PERIAF(I),1.D0)
          CFX(I)=COS(A)/M
          CFY(I)=SIN(A)/M
        ENDDO
        DO I=1,NPERIAF
          IVAR = ISTART
          DO ITMP=1,MAXVAR
            IF (SORSPE(ITMP)) THEN
              IVAR = IVAR +1
              DO J=1,NPOIN
                AMPL%ADR(IVAR)%P%ADR(I)%P%R(J)=
     &             AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) +
     &             ALLVAR%ADR(ITMP)%P%R(J)*CFX(I)
                PHAS%ADR(IVAR)%P%ADR(I)%P%R(J)=
     &             PHAS%ADR(IVAR)%P%ADR(I)%P%R(J) +
     &             ALLVAR%ADR(ITMP)%P%R(J)*CFY(I)
              ENDDO
            ENDIF
          ENDDO
        ENDDO
        !ONLY UPDATE ON THE FIRST CALL
        IF (ISTART.EQ.0) THEN
          DO I=1,NPERIAF
            !UPDATE THE NORMAL MATRIX (HALF BECAUSE OF SYMMETRY)
            DO J=1,I
              AM(I,J)                 = AM(I,J)+CFX(I)*CFX(J)*M
              AM(I+NPERIAF,J)         = AM(I+NPERIAF,J)+CFX(J)*CFY(I)*M
              AM(I+NPERIAF,J+NPERIAF) = AM(I+NPERIAF,J+NPERIAF) +
     &                               CFY(I)*CFY(J)*M
            ENDDO
          ENDDO  
          DO I=1,NPERIAF-1          
            DO J=I+1,NPERIAF
              AM(I+NPERIAF,J)         = AM(I+NPERIAF,J)+CFX(J)*CFY(I)*M
            ENDDO                          
          ENDDO
          DO J=1,NPERIAF
            AM(2*NPERIAF+1,J)         = AM(2*NPERIAF+1,J)+CFX(J)
            AM(2*NPERIAF+1,J+NPERIAF) = 
     &            AM(2*NPERIAF+1,J+NPERIAF)+CFY(J)
          ENDDO
        ENDIF

        !CALCULATE THE AVERAGE
        IVAR = ISTART
        DO ITMP=1,MAXVAR
          IF (SORSPE(ITMP)) THEN
            IVAR = IVAR +1
            DO J=1,NPOIN
              AMPL%ADR(IVAR)%P%ADR(NPERIAF+1)%P%R(J) =
     &           AMPL%ADR(IVAR)%P%ADR(NPERIAF+1)%P%R(J) +
     &           ALLVAR%ADR(ITMP)%P%R(J)/DBLE(M)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
! ESTABLISHES THE COEFFICIENT MATRICES AND INVERSES IT. MULTIPLIED BY
! RIGHT HAND SIDES, WE GET THE UNKOWNS OF LINEAR EQNS. NOW, AMPL
! CONTAINS THE AMPLITUDE OF THE SIN HARMONIC COMPONENTS OF SURFACE
! ELEVATION; PHAS CONTAINS THE AMPLITUDE OF THE COS HARMONIC
! COMPONENTS OF SURFACE ELEVATION.
!
      IF(LT.EQ.AFEND(ITIME)) THEN
        !CALCULATION OF THE FOURIER COMPONENTS
        IF (ISTART.EQ.0) THEN
          AM(2*NPERIAF+1,2*NPERIAF+1) = 1.0D0
          !USE SYMMETRY TO FILL THE MATRIX COMPLETELY
          DO I=1,2*NPERIAF
            DO J =I+1,2*NPERIAF+1
              AM(I,J) = AM(J,I)
            ENDDO
          ENDDO
          N=2*NPERIAF+1
          CALL INVMTX(AM,BM,N)
        ENDIF

        DO IVAR=ISTART+1,ISTART+NVAR
          DO J=1,NPOIN
            DO I=1,NPERIAF
              HA(I) = AMPL%ADR(IVAR)%P%ADR(I)%P%R(J)
              HA(I+NPERIAF) = PHAS%ADR(IVAR)%P%ADR(I)%P%R(J)
            ENDDO
            !AVERAGE
            I = NPERIAF+1
            HA(I+NPERIAF) = AMPL%ADR(IVAR)%P%ADR(I)%P%R(J)
            !GET COEFFCIENTS A AND B BY MAXTRIX MULTIPLICATION
            DO I = 1,NPERIAF
              AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) = 0.D0
              PHAS%ADR(IVAR)%P%ADR(I)%P%R(J) = 0.D0
              DO K=1,2*NPERIAF+1
                AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) =
     &             AMPL%ADR(IVAR)%P%ADR(I)%P%R(J)+BM(I,K)*HA(K)
                PHAS%ADR(IVAR)%P%ADR(I)%P%R(J) =
     &              PHAS%ADR(IVAR)%P%ADR(I)%P%R(J)+BM(I+NPERIAF,K)*HA(K)
              ENDDO
            ENDDO
            !AVERAGE
            I = NPERIAF+1
            AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) = 0.D0
            DO K=1,2*NPERIAF+1
              AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) =
     &           AMPL%ADR(IVAR)%P%ADR(I)%P%R(J)+BM(I+NPERIAF,K)*HA(K)
            ENDDO
          ENDDO

          !CONVERSION TO AMPLITUDE AND PHASE
          DO J = 1, NPOIN
            DO I = 1,NPERIAF
              CFX(1) = AMPL%ADR(IVAR)%P%ADR(I)%P%R(J)
              CFY(1) = PHAS%ADR(IVAR)%P%ADR(I)%P%R(J)
              AMPL%ADR(IVAR)%P%ADR(I)%P%R(J) =
     &           SQRT(CFX(1)**2+CFY(1)**2)
              PHAS%ADR(IVAR)%P%ADR(I)%P%R(J) =
     &          180.D0*ATAN2(CFY(1),CFX(1))/PI
              IF (PHAS%ADR(IVAR)%P%ADR(I)%P%R(J).LT.0.D0) THEN
                PHAS%ADR(IVAR)%P%ADR(I)%P%R(J)=
     &                PHAS%ADR(IVAR)%P%ADR(I)%P%R(J)+360.D0
              ENDIF
            ENDDO
          ENDDO
        ENDDO
        
        !WRITE THE DATA
        CALL SPECTRE_WRITE_DATA(NPOIN,FILE,NPERIAF,TEXTE,SORSPE,MAXVAR,
     &   AT,CALLID)
        
        !RESET DATA FOR THE NEXT ITERATION
        CALL SPECTRE_RESET(CALLID,NPERIAF,NPOIN,NVAR)
        IF(CALLID.EQ.NCALL)THEN
          AM = 0.D0
          ITIME = ITIME+1
          IF (ITIME.LE.NTAF) M = AFEND(ITIME)-AFBGN(ITIME)+1
        ENDIF
      ENDIF
      
      RETURN
      
      END

!> @brief    OUTPUTS THE AMPLITUDES AND PHASES AT EACH POINT OF INTEREST
!! @param[in] NPTS       NUMBER OF OUTPUT NODES
!! @param[in] LIST_PTS   LIST OF NODE NUMBERS
!! @param[in] NAME_PTS   LIST OF POINT NAMES
!! @param[in] SORSPE     MASK WHICH VARIABLES TO OUTPUT
!! @param[in] MAXVAR     MAXIMUM NUMBER OF OUTPUT VARIABLES
!! @param[in] TEXTE      LIST OF VARIABLE NAMES
!! @param[in] PERIAF     FOURIER ANALYSIS PERIODS



      SUBROUTINE SPECTRE_POINT
     & (NPTS , LIST_PTS ,NAME_PTS, SORSPE, MAXVAR, TEXTE, PERIAF)
      IMPLICIT NONE

!     INPUT VARIABLES
      INTEGER,            INTENT(IN) :: NPTS, MAXVAR, LIST_PTS(NPTS)
      LOGICAL,            INTENT(IN) :: SORSPE(MAXVAR)
      DOUBLE PRECISION,   INTENT(IN) :: PERIAF(NPERIAF)
      CHARACTER (LEN=32), INTENT(IN) :: NAME_PTS(NPTS)
      CHARACTER (LEN=16), INTENT(IN) :: TEXTE(MAXVAR)

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      DOUBLE PRECISION A,B
      DOUBLE PRECISION TMP1, TMP2

      INTEGER I,J, IVAR, ITMP, NVAR
!
!-----------------------------------------------------------------------
!
      IF (.NOT.USE_SPECTRE) RETURN
      NVAR = COUNT(SORSPE)
      IF (NVAR.EQ.0) RETURN


      IVAR = 0
      DO ITMP = 1,MAXVAR
        IF (SORSPE(ITMP)) THEN
          IVAR   = IVAR+1
          WRITE (LU,*) '**********************************************'
          WRITE (LU,*) TEXTE(ITMP)
          DO I = 1, NPERIAF
            IF(NPTS.GT.0) THEN
              WRITE(LU,*) ' '
              WRITE(LU,*) ' '
              WRITE(LU,*) ' '
              WRITE(LU,*) 'ANALYSE OF PERIOD ', PERIAF(I), ' S :'
              WRITE(LU,*) ' '
              WRITE(LU,90) 'NOM DE POINT', 'AMPLITUDE', 'PHASE'
              WRITE(LU,*) ' '
              DO J = 1, NPTS
!               IN PARALLEL POINT DOES NOT ALWAYS EXIST, MAYBE ELSEWHERE
                IF(NCSIZE.GT.1) THEN
                  A=0.D0
                  B=0.D0
                  IF(LIST_PTS(J).GT.0) THEN
                    A=AMPL%ADR(IVAR)%P%ADR(I)%P%R(LIST_PTS(J))
                    B=PHAS%ADR(IVAR)%P%ADR(I)%P%R(LIST_PTS(J))
                  ENDIF
!                 AD: AVOID I/O OF ACTIVE FUNCTION RESULTS
                  TMP1 = P_MIN(A)+P_MAX(A)
                  TMP2 = P_MIN(B)+P_MAX(B)
                  WRITE(LU,100) NAME_PTS(J),TMP1, TMP2
                ELSE
                  WRITE(LU,100) NAME_PTS(J),
     &                        AMPL%ADR(IVAR)%P%ADR(I)%P%R(LIST_PTS(J)),
     &                        PHAS%ADR(IVAR)%P%ADR(I)%P%R(LIST_PTS(J))
                ENDIF
              ENDDO
            ENDIF
          ENDDO
        ENDIF
      ENDDO
!
 90   FORMAT(1X, A15, A16  , A11  )
 100  FORMAT(1X, A15, F16.3, F11.2)
!
!-----------------------------------------------------------------------
!
      RETURN
      END

!> @brief    WRITE A SPECTRAL OUTPUT FILE

!! @param[in] MESH          THE OUTPUT MESH
!! @param[in] FILE          THE FILE TO WRITE TO
!! @param[in] NPERIAF       NUMBER OF FOURIER PERIODS
!! @param[in] TEXTE         LIST OF VARIABLE NAMES
!! @param[in] SORSPE        MASK WHICH VARIABLES TO OUTPUT
!! @param[in] MAXVAR        MAXIMUM NUMBER OF OUTPUT VARIABLES
!! @param[in] MARDAT        THE DATE
!! @param[in] MARTIM        THE TIME
!! @param[in] NPLAN         NUMBER OF VERTICAL NODES
!! @param[in] CALLID        THE NUMBER OF THE CALL

      SUBROUTINE SPECTRE_WRITE_INIT
     &     (MESH,FILE,NPERIAF,TEXTE,SORSPE,MAXVAR,MARDAT,MARTIM,NPLAN,
     &      CALLID)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE UTILS_SERAFIN
      USE INTERFACE_HERMES

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      TYPE(BIEF_FILE), INTENT(IN)   :: FILE
      CHARACTER(LEN=32), INTENT(IN) :: TEXTE(MAXVAR)
      LOGICAL, INTENT(IN) :: SORSPE(MAXVAR)
      INTEGER, INTENT(IN) :: NPERIAF,MARDAT(3),MARTIM(3),MAXVAR,NPLAN
      INTEGER, INTENT(IN) :: CALLID
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES

      INTEGER :: IERR,NDP,IPOIN,NPOIN,NVAR,ISTART
      CHARACTER(LEN=80), PARAMETER :: TITLE =
     & 'TIDAL COMPONENTS FILE'
      CHARACTER(LEN=32),ALLOCATABLE :: VARNAME(:)
      INTEGER, ALLOCATABLE :: IPOBO(:)

!***********************************************************************

      IF (.NOT.USE_SPECTRE) RETURN
      NVAR = COUNT(SORSPE)
      IF (NVAR.EQ.0) RETURN

      ISTART=IVARSTART(CALLID)

      NPOIN= MESH%NPOIN

      ALLOCATE(IPOBO(NPOIN),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR, 'IPOBO')
      IPOBO = 0
      IF (NCSIZE.LE.1) THEN
        !CASE OF FILES WITHOUT PARALLELISM
        DO IPOIN = 1,MESH%NPTFR
          IPOBO(MESH%NBOR%I(IPOIN)) = IPOIN
        ENDDO
      ELSE
        !KNOLG (ONLY IN THE EVENT OF PARALLEL MODE)
        DO IPOIN = 1,MESH%NPOIN
          IPOBO(IPOIN) = MESH%KNOLG%I(IPOIN)
        ENDDO
      ENDIF

      CALL SPECTRE_VARNAME(NPERIAF,TEXTE,SORSPE,MAXVAR,VARNAME)

      CALL SET_HEADER(FILE%FMT,FILE%LU,TITLE,(2*NPERIAF+1)*NVAR,
     &   VARNAME,IERR)
      CALL CHECK_CALL(IERR,'SPECTRE:SET_HEADER')

      ! WRITE THE MESH
      NDP  = MESH%NDS(MESH%TYPELM+1,3)
      CALL SET_MESH(FILE%FMT,FILE%LU,MESH%DIM1,MESH%TYPELM,NDP,
     &                MESH%NPTFR,NPTIR,MESH%NELEM,
     &                MESH%NPOIN,MESH%IKLE%I,IPOBO,IPOBO,
     &                MESH%X%R,MESH%Y%R,NPLAN,MARDAT,MARTIM,
     &                MESH%X_ORIG,MESH%Y_ORIG,IERR)
      CALL CHECK_CALL(IERR,'SPECTRE:SET_MESH')

      DEALLOCATE(IPOBO)
      DEALLOCATE(VARNAME)

      END SUBROUTINE

!> @brief    Make the variable names
!! @param[in] NPERIAF       NUMBER OF FOURIER PERIODS
!! @param[in] TEXTE         LIST OF VARIABLE NAMES
!! @param[in] SORSPE        MASK WHICH VARIABLES TO OUTPUT
!! @param[in] MAXVAR        MAXIMUM NUMBER OF OUTPUT VARIABLES
!! @param[out] VARNAME      VARIABLE NAMES

      SUBROUTINE SPECTRE_VARNAME
     &     (NPERIAF,TEXTE,SORSPE,MAXVAR,VARNAME)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE UTILS_SERAFIN
      USE INTERFACE_HERMES

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      CHARACTER(LEN=32),INTENT(IN) :: TEXTE(MAXVAR)
      LOGICAL, INTENT(IN)  :: SORSPE(MAXVAR)
      INTEGER, INTENT(IN) :: NPERIAF,MAXVAR
      CHARACTER(LEN=32), INTENT(OUT), ALLOCATABLE :: VARNAME(:)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES

      INTEGER :: I,II,N,IVAR,NVAR,IERR
      CHARACTER (LEN=3) :: CHAR3

!***********************************************************************

      NVAR=COUNT(SORSPE)
      ALLOCATE(VARNAME(NVAR*(2*NPERIAF+1)),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VARNAME')
      N  = 0
      II = 0
      DO IVAR = 1,MAXVAR
        IF (SORSPE(IVAR)) THEN
          N = N + 1
          DO I =1,NPERIAF+1
            WRITE(CHAR3,'(I3.3)') I
            IF (I.LE.NPERIAF) THEN
              II = II+1
              VARNAME(II) = TEXTE(IVAR)(1:10)//'AMP'//CHAR3//
     &         TEXTE(IVAR)(17:32)
              II=II+1
              VARNAME(II) = TEXTE(IVAR)(1:10)//'PHA'//CHAR3//
     &          'DEG             '
            ELSE
              II = II+1
              VARNAME(II) = TEXTE(IVAR)(1:10)//'AVG   '//
     &         TEXTE(IVAR)(17:32)
            ENDIF
          ENDDO
        ENDIF
      ENDDO

      END SUBROUTINE



!> @brief    WRITE A SPECTRAL OUTPUT FILE

!! @param[in] NPOIN         NUMBER OF POINTS
!! @param[in] FILE          THE FILE TO WRITE TO
!! @param[in] NPERIAF       NUMBER OF FOURIER PERIODS
!! @param[in] TEXTE         LIST OF VARIABLE NAMES
!! @param[in] SORSPE        MASK WHICH VARIABLES TO OUTPUT
!! @param[in] MAXVAR        MAXIMUM NUMBER OF OUTPUT VARIABLES
!! @param[in] AT            THE TIME
!! @param[in] CALLID        THE NUMBER OF THE CALL

      SUBROUTINE SPECTRE_WRITE_DATA
     &     (NPOIN,FILE,NPERIAF,TEXTE,SORSPE,MAXVAR,AT,CALLID)

!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE UTILS_SERAFIN
      USE INTERFACE_HERMES

      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INPUT PARAMETERS
      TYPE(BIEF_FILE),  INTENT(IN)  :: FILE
      CHARACTER(LEN=32),INTENT(IN)  :: TEXTE(MAXVAR)
      LOGICAL, INTENT(IN)           :: SORSPE(MAXVAR)
      INTEGER, INTENT(IN)           :: NPERIAF,MAXVAR,NPOIN
      INTEGER, INTENT(IN)           :: CALLID
      DOUBLE PRECISION, INTENT(IN)  :: AT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES

      INTEGER :: I,II,IERR,IVAR,NVAR,ISTART
      CHARACTER(LEN=32), DIMENSION(:), ALLOCATABLE :: VARNAME

!***********************************************************************

      IF (.NOT.USE_SPECTRE) RETURN
      
      NVAR = COUNT(SORSPE)
      IF (NVAR.EQ.0) RETURN

      ISTART=IVARSTART(CALLID)

      ALLOCATE(VARNAME(NVAR*(2*NPERIAF+1)),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR, 'VARNAME')

      CALL SPECTRE_VARNAME(NPERIAF,TEXTE,SORSPE,MAXVAR,VARNAME)

      II = 0
      DO IVAR=ISTART+1,ISTART+NVAR
        DO I =1,NPERIAF+1
        !WRITE AMPLITUDE
          II =  II+1
          !ITIME-1 BECAUSE HERMES STARTS COUNTING AT ZERO
          !NOTE THAT THE TIME WRITTEN IS THE LAST TIME STEP OF THE ANALYSIS PERIOD
          CALL ADD_DATA(FILE%FMT,FILE%LU,VARNAME(II),AT,ITIME-1,II.EQ.1,
     &                  AMPL%ADR(IVAR)%P%ADR(I)%P%R,NPOIN,IERR)
          CALL CHECK_CALL(IERR,'SPECTRE:ADD_DATA')
          ! WRITE PHASE
          IF (I.LE.NPERIAF) THEN
            II =  II+1
            CALL ADD_DATA(FILE%FMT,FILE%LU,VARNAME(II),AT,ITIME-1,
     &                .FALSE.,PHAS%ADR(IVAR)%P%ADR(I)%P%R,NPOIN,IERR)
            CALL CHECK_CALL(IERR,'SPECTRE:ADD_DATA')
          ENDIF
        ENDDO
      ENDDO

      DEALLOCATE(VARNAME)
      
      END SUBROUTINE

!> @brief DEALLOCATES MEMORY FOR SPECTRE

      SUBROUTINE SPECTRE_END

      USE BIEF
      IMPLICIT NONE
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      ! LOCAL VARIABLES

      INTEGER :: IERR

!***********************************************************************

      IVARSTART  = 0
      NVARCUM    = 0
      ITIME      = 1
      FIRST_CALL = .TRUE.
      NCALL      = 0
      IF (.NOT.USE_SPECTRE) RETURN

      DEALLOCATE(AFBGN,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::AFBGN')
      DEALLOCATE(AFEND,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::AFEND')
      
      DEALLOCATE(CFX,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::CFX')
      DEALLOCATE(CFY,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::CFY')

      DEALLOCATE(AM,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::AM')
      DEALLOCATE(BM,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::BM')
      DEALLOCATE(HA,STAT=IERR)
      CALL CHECK_CALL(IERR,'SPECTRE_END::HA')

      CALL BIEF_DEALLOBJ(AMPL)
      CALL BIEF_DEALLOBJ(PHAS)

      END SUBROUTINE

      END MODULE
