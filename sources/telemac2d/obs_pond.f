!                         ***************
                          MODULE OBS_POND
!                         ***************
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Module containing all subroutines to deal with
!+        the specifics of a pond, defined as correspondance table
!+        of a volume and a free surface level.
!         The volume would increase of decrease according to
!+        discharges in and out of the volume. Variations in tracers
!+        would also be recorded.
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2023
!+        V8P5
!+        Initial implementation.
!
!details
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF, ONLY : IPID
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_CTRL
!      > KWORD and parameters, GEO and VAR
!
      TYPE OBJ_POND
!
        INTEGER :: NWORD = 4
        CHARACTER(LEN=32) :: KWORD(4) = (/
     &    'INITIAL WATER LEVEL             ' ,    !  1: WLVL
     &    'INITIAL TRACER CONCENTRATION    ' ,    !  2: T
     &    'H                               ' ,    !  3: H
     &    'V                               ' /)   !  4: V
!
!       GEOMETRY AS READ FROM THE FILE, SHARED ACCROSS ALL IPIDS
        INTEGER NLVEL,NTRAC,OID
        CHARACTER(LEN=32) NAME
        DOUBLE PRECISION WLVL,SUMV
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: H,V,T
!
!       MASKING OF ELEMENTS (NUMBER OF ELEMENTS, ELEMENT NUMBERS)
        INTEGER :: NELMSK
        INTEGER, ALLOCATABLE, DIMENSION(:) :: IEMSK
!
      END TYPE OBJ_POND
!
!======================================================================
!
!     SAVED ARRAY OF CONTROL LOCATIONS (OBJ_CTRL)
!
      INTEGER N_PONDS
      TYPE(OBJ_POND), TARGET, ALLOCATABLE, DIMENSION(:) :: OBS_PND
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_PND_SETTINGS
!                    ********************************
!
     &( IFIC,J,IERR )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Set a default value for all parameters defining the pond
!+        (see DICO in the module declaration above).
!+        Then reads and set these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE OBSTACLES
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2023
!+        V8P5
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!| J       |-->| ID NUMBER OF THE OBSTACLE
!| IERR    |<--| ERROR CODE IN CASE OF TROUBLES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) ::  IFIC, J
      INTEGER, INTENT(INOUT) :: IERR
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     SET DEFAULT VALUES
!
      OBS_PND(J)%WLVL = 0.D0
      OBS_PND(J)%SUMV = 0.D0
      OBS_PND(J)%NLVEL = 0
      OBS_PND(J)%NTRAC = 0
      OBS_PND(J)%NELMSK = 0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     READ NUMBER OF PONDS FOR MEMORY ALLOCATION
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 =  MAX( INDEX(STRING(K1:K4), ':'),
     &           INDEX(STRING(K1:K4), '=') ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I = 1,OBS_PND(J)%NWORD
        K5 = VERIFY(OBS_PND(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_PND(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
        READ(STRING(K3:K4),*) OBS_PND(J)%WLVL
      ELSEIF( K.EQ.2 ) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        I = 1
        K2 = INDEX(STRING(1:), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4), ';') + K3 - 1
        DO WHILE( K1.LT.K2 )
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4), ';') + K1
        ENDDO
        IF( OBS_PND(J)%NTRAC.NE.0 .AND.
     &      OBS_PND(J)%NTRAC .NE. I+1 ) GOTO 101
        OBS_PND(J)%NTRAC = I + 1
!       2. ALLOCATE AND PARSE ARRAY
        ALLOCATE(OBS_PND(J)%T(OBS_PND(J)%NTRAC))
        READ(STRING(K3:K4),*) OBS_PND(J)%T(:)
      ELSEIF( K.EQ.3 ) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        I = 1
        K2 = INDEX(STRING(1:), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4), ';') + K3 - 1
        DO WHILE( K1.LT.K2 )
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4), ';') + K1
        ENDDO
        IF( OBS_PND(J)%NLVEL.NE.0 .AND.
     &      OBS_PND(J)%NLVEL .NE. I+1 ) GOTO 101
        OBS_PND(J)%NLVEL = I + 1
!       2. ALLOCATE AND PARSE ARRAY
        ALLOCATE(OBS_PND(J)%H(OBS_PND(J)%NLVEL))
        READ(STRING(K3:K4),*) OBS_PND(J)%H(:)
      ELSEIF( K.EQ.4 ) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        I = 1
        K2 = INDEX(STRING(1:), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4), ';') + K3 - 1
        DO WHILE( K1.LT.K2 )
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4), ';') + K1
        ENDDO
        IF( OBS_PND(J)%NLVEL.NE.0 .AND.
     &      OBS_PND(J)%NLVEL .NE. I+1 ) GOTO 101
        OBS_PND(J)%NLVEL = I + 1
!       2. ALLOCATE AND PARSE ARRAY
        ALLOCATE(OBS_PND(J)%V(OBS_PND(J)%NLVEL))
        READ(STRING(K3:K4),*) OBS_PND(J)%V(:)
      ELSE
        BACKSPACE(IFIC)
        RETURN
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_PND_SETTINGS'
      WRITE(LU,*) '    THE POND H AND V CHARACTERISTICS DO NOT'
      WRITE(LU,*) '    SEEM TO MATCH IN SIZE: ',OBS_PND(J)%NAME
      CALL PLANTE(1)
      STOP
!
 201  CONTINUE
!     _________________________________________________________________
!     SET THE INITIAL STORAGE VALUE
      IF( ALLOCATED(OBS_PND(J)%V) .AND. ALLOCATED(OBS_PND(J)%H) ) THEN
        CALL SET_OBJ_PONDWLVL( OBS_PND(J)%NLVEL,
     &    OBS_PND(J)%WLVL,OBS_PND(J)%H,OBS_PND(J)%SUMV,OBS_PND(J)%V )
      ELSE
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_PND_SETTINGS'
        WRITE(LU,*) '    THE POND H AND V CHARACTERISTICS DO NOT'
        WRITE(LU,*) '    SEEM TO BE COMPLETE FOR: ',OBS_PND(J)%NAME
        CALL PLANTE(1)
        STOP
      ENDIF
!
      IERR = -1
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBJ_PONDWLVL
!                       ***************************
!
     &( NL,XA,YA,XB,YB )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Re-interpolate reference water level given SUNV and
!         the function H = fct(V)
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2023
!+        V8P5
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O     |<->| AN OBSTACLE' DEFINITION, IN THE CASE OF STORAGE POND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: NL
      DOUBLE PRECISION, INTENT(IN) :: XA,YA(NL),YB(NL)
      DOUBLE PRECISION, INTENT(INOUT) :: XB
!
      INTEGER IDR
      DOUBLE PRECISION ALPHA
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     LOOKING FOR MORE TIME
      IDR = 0
      DO IDR = 1,NL-1
        IF( XA.GE.YA(IDR) .AND. XA.LT.YA(IDR+1) ) EXIT
      ENDDO
      ALPHA = ( YA(IDR)-XA ) / ( YA(IDR)-YA(IDR+1) )
!     _________________________________________________________________
!     INTERPOLATING VALUES
      XB = (1.D0-ALPHA)*YB(IDR) + ALPHA*YB(IDR+1)
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBJ_PONDWLVL
!
!======================================================================
!
      END MODULE OBS_POND
