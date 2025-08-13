!                         ***************
                          MODULE OBS_POND
!                         ***************
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Module containing all subroutines to deal with
!+        the specifics of a pond.
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2023
!+        V9P1
!+        Initial implementation.
!
!details  Ponds are defined as a correspondance table of a volume and
!+          a free surface level.
!         The volume would increase or decrease according to
!+          discharges in and out of the volume. Variations in tracers
!+          would also be recorded.
!+        Ponds can either be reals (i.e. a polygon masking a part of
!+          the mesh) or virtual (i.e. outside of the mesh, not liked
!+          to a polygon).
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
!
      IMPLICIT NONE
!
!=======================================================================
!
!     STRUCTURE OBJ_POND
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
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: H,V,T,SUMT
!
!       MASKING OF ELEMENTS (NUMBER OF ELEMENTS, ELEMENT NUMBERS)
        INTEGER :: NELMSK
        INTEGER, ALLOCATABLE, DIMENSION(:) :: IEMSK
!
      END TYPE OBJ_POND
!
!=======================================================================
!
!     SAVED ARRAY FOR PONDS (OBJ_POND)
!
      INTEGER :: N_PONDS = 0
      TYPE(OBJ_POND), ALLOCATABLE, DIMENSION(:) :: OBS_PND
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_PND_SETTINGS
!                     ********************************
!
     &( IFIC,J )
!
!***********************************************************************
! BIEF   V9P1
!***********************************************************************
!
!brief    Set a default value for all parameters defining the pond
!+        (see DICO in the module declaration above).
!+        Then reads and sets these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE OBSTACLES
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2023
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!| J       |-->| ID NUMBER OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IFIC,J
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,K,K0,K1,K2,K3,K4,K5
      CHARACTER(LEN=2500) :: STRING
!
!-----------------------------------------------------------------------
!     _________________________________________________________________
!     SET DEFAULT VALUES (AND ALLOCATED ARRAYS)
!
      OBS_PND(J)%WLVL = 0.D0
      OBS_PND(J)%SUMV = 0.D0
      OBS_PND(J)%NLVEL = 0
      OBS_PND(J)%NELMSK = 0
      OBS_PND(J)%NTRAC = 0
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
      IF(K1.EQ.0) THEN
        GO TO 100
      ELSEIF(STRING(K1:K1).EQ.'#') THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 = MAX(INDEX(STRING(K1:K4), ':'),
     &         INDEX(STRING(K1:K4), '=')) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I=1,OBS_PND(J)%NWORD
        K5 = VERIFY(OBS_PND(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF(OBS_PND(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2)) THEN
          K = I
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF(K.EQ.1) THEN
        READ(STRING(K3:K4),*) OBS_PND(J)%WLVL
      ELSEIF(K.EQ.2) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        STRING(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(STRING(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4+1), ';') + K3 - 1
        DO WHILE(K1.LT.K2)
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4+1), ';') + K1
        ENDDO
        IF(OBS_PND(J)%NTRAC .NE. 0) GOTO 102
!       1. ALLOCATE
        OBS_PND(J)%NTRAC = I
        ALLOCATE(OBS_PND(J)%SUMT(OBS_PND(J)%NTRAC))
        ALLOCATE(OBS_PND(J)%T(OBS_PND(J)%NTRAC))
!       2. RESET AND PARSE ARRAY
        OBS_PND(J)%SUMT = 0.D0
        READ(STRING(K3:K4),*) OBS_PND(J)%T(:)
      ELSEIF(K.EQ.3) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        STRING(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(STRING(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4+1), ';') + K3 - 1
        DO WHILE(K1.LT.K2)
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4+1), ';') + K1
        ENDDO
        IF(OBS_PND(J)%NLVEL.NE.0 .AND. OBS_PND(J)%NLVEL.NE.I) GOTO 101
        OBS_PND(J)%NLVEL = I
!       2. ALLOCATE AND PARSE ARRAY
        ALLOCATE(OBS_PND(J)%H(OBS_PND(J)%NLVEL))
        READ(STRING(K3:K4),*) OBS_PND(J)%H(:)
!       CHECK THE ORDER OF VALUES
      ELSEIF(K.EQ.4) THEN
!       PARSE ARRAY OF ';'-SEPARATED VALUES
!       1. COUNT ';' AND REPLACE BY SPACES
        STRING(K4+1:K4+1) = ';'
        I = 1
        K2 = INDEX(STRING(1:K4+1), ';', BACK=.TRUE.)
        K1 = INDEX(STRING(K3:K4+1), ';') + K3 - 1
        DO WHILE(K1.LT.K2)
          I = I + 1
          STRING(K1:K1) = ' '
          K1 = INDEX(STRING(K1+1:K4+1), ';') + K1
        ENDDO
        IF(OBS_PND(J)%NLVEL.NE.0 .AND. OBS_PND(J)%NLVEL.NE.I) GOTO 101
        OBS_PND(J)%NLVEL = I
!       2. ALLOCATE AND PARSE ARRAY
        ALLOCATE(OBS_PND(J)%V(OBS_PND(J)%NLVEL))
        READ(STRING(K3:K4),*) OBS_PND(J)%V(:)
      ELSE
        GOTO 201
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
 102  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_PND_SETTINGS'
      WRITE(LU,*) '    YOU SEEM TO HAVE MULTIPLE DEFINITIONS OF TRACERS'
      WRITE(LU,*) '    FOR YOUR POND: ',OBS_PND(J)%NAME
      CALL PLANTE(1)
      STOP
!
 201  CONTINUE
      BACKSPACE(IFIC)
!     _________________________________________________________________
!     SET THE INITIAL STORAGE VALUE
      IF(ALLOCATED(OBS_PND(J)%V) .AND. ALLOCATED(OBS_PND(J)%H)) THEN
!
! /!\ YOU CHECK THAT THE VALUES PROVIDED ARE IN ORDER
!
!       ~~~> LOOKING FOR MORE TIME
        IF( OBS_PND(J)%NLVEL.EQ.1 ) THEN
          K = 1
        ELSE
          DO K=1,OBS_PND(J)%NLVEL-1
            IF(OBS_PND(J)%WLVL.GE.OBS_PND(J)%H(K) .AND.
     &         OBS_PND(J)%WLVL.LT.OBS_PND(J)%H(K+1)) EXIT
          ENDDO
        ENDIF
!       ~~~> FILLING THE POND
        IF( K.EQ.OBS_PND(J)%NLVEL ) THEN
          OBS_PND(J)%SUMV = OBS_PND(J)%V(K) *
     &       OBS_PND(J)%WLVL / OBS_PND(J)%H(K)
        ELSE
          OBS_PND(J)%SUMV = OBS_PND(J)%V(K) +
     &       (OBS_PND(J)%WLVL - OBS_PND(J)%H(K)) *
     &       (OBS_PND(J)%V(K+1) - OBS_PND(J)%V(K)) /
     &       (OBS_PND(J)%H(K+1) - OBS_PND(J)%H(K))
        ENDIF
!     ~~~> TRACING THE POND
        IF(OBS_PND(J)%NTRAC.GT.0) THEN
          DO I=1,OBS_PND(J)%NTRAC
            OBS_PND(J)%SUMT(I) = OBS_PND(J)%SUMV * OBS_PND(J)%T(I)
          ENDDO
        ENDIF
!
      ELSE
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_PND_SETTINGS'
        WRITE(LU,*) '    THE POND H: AND V: CHARACTERISTICS DO NOT'
        WRITE(LU,*) '    SEEM TO BE PRESENT FOR: ',OBS_PND(J)%NAME
        CALL PLANTE(1)
        STOP
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_PND_VARIABLE
!                       ***************************
!
     &( POND )
!
!**********************************************************************
! BIEF   V9P1
!**********************************************************************
!
!brief    Re-interpolate reference water level given SUMV and
!         the function H = fct(V)
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2023
!+        V9P1
!+        Initial implementation.
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2025
!+        V9P1
!+        Allowing the hydrodynamic to be linearly extrapolated outside
!+        the capacity definition of the POND.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| POND   |<->| AN OBSTACLE' DEFINITION, IN THE CASE OF STORAGE POND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_POND), INTENT(INOUT) :: POND
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IDR
!
!-----------------------------------------------------------------------
!     _________________________________________________________________
!     HYDRODYNAMIC OF THE POND
!
!     ~~~> LOOKING FOR MORE TIME
      IDR = 0
      DO IDR=1,POND%NLVEL-1
        IF(POND%SUMV.GE.POND%V(IDR).AND.POND%SUMV.LT.POND%V(IDR+1)) EXIT
      ENDDO
!
!     ~~~> EXTRAPOLATE VALUES ABOVE
      IF( IDR.GE.POND%NLVEL ) THEN
        IF( POND%NLVEL.EQ.1 ) THEN
          POND%WLVL = POND%H(1)
        ELSEIF( POND%SUMV.GE.POND%V(POND%NLVEL) ) THEN
          IF( POND%V(POND%NLVEL).GT.0.D0 ) THEN
            POND%WLVL = POND%H(POND%NLVEL)*POND%SUMV/POND%V(POND%NLVEL)
          ELSE
            POND%WLVL = POND%H(POND%NLVEL)
          ENDIF
        ENDIF
!     ~~~> INTERPOLATING VALUES
      ELSE
        POND%WLVL = POND%H(IDR) + (POND%SUMV - POND%V(IDR)) *
     &               (POND%H(IDR+1) - POND%H(IDR)) /
     &               (POND%V(IDR+1) - POND%V(IDR))
      ENDIF
!
!     _________________________________________________________________
!     CONCENTRATION OF THE POND
!
!     ~~~>
      IF(POND%SUMV.GT.1.D-13) THEN
        IF(POND%NTRAC.GT.0) THEN
          DO IDR=1,POND%NTRAC
            POND%T(IDR) = POND%SUMT(IDR) / POND%SUMV
          ENDDO
        ENDIF
      ELSE
!       RESET TO ZERO THE TRACERS WITHIN A DRIED POND OR NOT ?
!        POND%T = 0.D0
!       CAN YOU MAKE THIS CHOICE USER DEPENDANT ?
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_PND_VARIABLE
!
!=======================================================================
!
      END MODULE OBS_POND
