!                       *****************
                        SUBROUTINE PRESEL
!                       *****************
!
     &(IKLE,TRAV1,NELEM,NELMAX,NDP,TEXTE,NBFOND,SORLEO,COLOR,
     & NSFOND,NVARIN,NVAROU,MAILLE)
!
!***********************************************************************
! STBTEL V5P2
!***********************************************************************
!
!brief    Preprocess parameters and data before calling FMTSEL
!+           TRIGRID file
!
!history  J-M HERVOUET (LNH)
!+        07/12/88
!+        V5P2
!+   Creation of the subroutine.
!
!history  J-M JANIN (LNH), A. WATRIN (LNH)
!+        19/02/93
!+        V5P2
!+   Modifications.
!
!history  S.E.BOURBAN (EDF R&D)
!+        08/11/2022
!+        V8P4
!+   Translation of French comments into English and addition
!+     of DOXYGEN tags for automated documentation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE      |<->| CONNECTIVITY
!| TRAV1     |<->| WORKING ARRAYS
!| NELEM     |-->| TOTAL NUMBER OF ELEMENTS IN THE MESH
!| NPMAX     |-->| ACTUAL SIWE OF THE X AND Y ARRAYS
!|           |   | (NPMAX = NPOIN + 0.1*NELEM)
!| NDP       |-->| NUMBER OF NODE PER ELEMENT
!| TEXTE     |<->| NAMES AND UNITS OF THE VARIABLES
!| NBFOND    |-->| NUMBER OF BATHYMETRIC FILES (5 MAXI)
!| SORLEO    |-->| VARIABLES THAT WE WISH TO WRITE TO (26 BOOLS)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NDP,NELEM,NELMAX,NBFOND,NVARIN
      INTEGER, INTENT(INOUT) :: NSFOND,NVAROU
      INTEGER, INTENT(INOUT) :: TRAV1(NELEM,NDP)
      INTEGER, INTENT(IN) :: IKLE(NELMAX,NDP)
      CHARACTER(LEN=32), INTENT(INOUT) :: TEXTE(26)
      CHARACTER(LEN=9), INTENT(IN) :: MAILLE
      LOGICAL, INTENT(INOUT) :: SORLEO(26),COLOR
!
      INTEGER I,IDP,IELEM
!
!-----------------------------------------------------------------------
!
!     IKLE IS REBUILD DEPENDING ON THE TOTAL NUMBER OF ELEMENTS
!     THE RESULT IS SET TO THE WORKIGN ARRAY TRAV1
!
      DO IELEM = 1 , NELEM
        DO IDP = 1 , NDP
          TRAV1(IELEM,IDP) = IKLE(IELEM,IDP)
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
!     VARIABLE NAMES TAKEN FROM THE GEOMETRIE FILE
!     ARRAY MARKING THOSE THAT WILL BE EVENTUALLY WRITTEN
!
      DO I = 1 , 26
        SORLEO(I) = .FALSE.
      ENDDO
!
      NVAROU = NVARIN
      IF (NVAROU.GT.0) THEN
        DO I = 1 , NVAROU
          SORLEO(I) = .TRUE.
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
!     ADDING BATHYMETRY THEN NODE COLOUR THEN A DUMMY VARIABLE
!     IF NECESSARY AS OUTPUT VARIABLES
!
      IF (NBFOND.GT.0.AND.NSFOND.EQ.0.AND.NVAROU.LT.26) THEN
        NVAROU = NVAROU + 1
        SORLEO(NVAROU) = .TRUE.
        IF (LNG.EQ.LNG_FR)
     &    TEXTE(NVAROU)='FOND                            '
        IF (LNG.EQ.LNG_EN)
     &    TEXTE(NVAROU)='BOTTOM                          '
        NSFOND = NVAROU
      ELSEIF (NBFOND.EQ.0) THEN
        NSFOND = 0
      ENDIF
!
      IF (COLOR) THEN
        IF (NVAROU.LT.26) THEN
          NVAROU = NVAROU + 1
          SORLEO(NVAROU) = .TRUE.
          TEXTE(NVAROU) = 'COULEUR                         '
        ELSE
          COLOR = .FALSE.
        ENDIF
      ENDIF
!
      IF(NVAROU.EQ.0) THEN
        SORLEO(1) = .TRUE.
        IF(MAILLE.NE.'ADCIRC') THEN
          TEXTE(1) = 'MAILLAGE                        '
        ELSE
          IF (LNG.EQ.LNG_FR) TEXTE(1)='FOND                            '
          IF (LNG.EQ.LNG_EN) TEXTE(1)='BOTTOM                          '
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
