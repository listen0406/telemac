!> @brief User modification of name of output variables
!!
!! @param[in,out] TEXTE        SEE ABOVE
!! @param[in,out] TEXTPR       SEE ABOVE
!! @param[in,out] MNEMO        MNEMONIC FOR 'VARIABLES FOR GRAPHIC OUTPUTS'
!! @param[in]     NPERIAF      NUMBER OF PERIODS FOR FOURRIER ANALYSIS
!! @param[in]     NTRAC        NUMBER OF TRACERS
!! @param[in]     NAMETRAC     NAME OF TRACERS (GIVEN BY KEYWORDS)
!! @param[in]     N_NAMES_PRIV NUMBER OF NAMES OF PRIVATE VARIABLES GIVEN
!! @param[in]     NAMES_PRIVE  NAME OF PRIVATE VARIABLES GIVEN BY USER
!! @param[in]     SECCURRENTS  IF YES SECONDARY CURRENTS COMPUTED
!! @param[in]     NADVAR
!! @param[in]     NAMES_ADVAR
      SUBROUTINE USER_NOMVAR_TELEMAC2D
     &(TEXTE,TEXTPR,MNEMO,NPERIAF,NTRAC,NAMETRAC,N_NAMES_PRIV,
     & NAMES_PRIVE,SECCURRENTS,NADVAR,NAMES_ADVAR)
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)              :: NPERIAF,NTRAC,N_NAMES_PRIV
      INTEGER, INTENT(IN)              :: NADVAR
      CHARACTER(LEN=32), INTENT(INOUT) :: TEXTE(*),TEXTPR(*)
      CHARACTER(LEN=8),  INTENT(INOUT) :: MNEMO(*)
      CHARACTER(LEN=32), INTENT(IN)    :: NAMETRAC(*),NAMES_PRIVE(4)
      CHARACTER(LEN=32), INTENT(IN)    :: NAMES_ADVAR(*)
      LOGICAL, INTENT(IN)              :: SECCURRENTS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      TEXTE(23)   = 'BINGHM VISCOSITYPA.S            '
      TEXTE(24)   = 'YIELD STRESS    PA              '
      TEXTE(25)   = 'FLUID DENSITY   KG/M3           '
      TEXTPR(23) = 'BINGHM VISCOSITYPA.S            '
      TEXTPR(24) = 'YIELD STRESS    PA              '
      TEXTPR(25) = 'FLUID DENSITY   KG/M3           '
!
!-----------------------------------------------------------------------
!
      RETURN
      END
