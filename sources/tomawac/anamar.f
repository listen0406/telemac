!> @brief SPECIFIES AN ANALYTICAL TIDE :
!!        WATER LEVEL AND CURRENT SPEED ARE VARIABLE IN TIME.
!!
!! @param[in]     AT     COMPUTATION TIME
!! @param[in]     DDC    DATE OF COMPUTATION BEGINNING
!! @param[out]    DZHDT  VARIATION TEMPORELLE DE LA HAUTEUR DE MAREE
!! @param[out]    LT     NUMBER OF THE TIME STEP CURRENTLY SOLVED
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     UC     CURRENT VELOCITY ALONG X AT THE MESH POINTS
!! @param[in]     VC     CURRENT VELOCITY ALONG Y AT THE MESH POINTS
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
!! @param[out]    ZM     DEPTH AT TIME AT, AT THE MESH POINTS
!! @param[in]     ZM1    DEPTH AT TIME TM1, AT THE MESH POINTS
!! @param[in]     ZM2    DEPTH AT TIME TM2, AT THE MESH POINTS
      SUBROUTINE ANAMAR
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_ANAMAR => ANAMAR
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!
      ! USER FUNCTION
      CALL USER_ANAMAR
!
!-----------------------------------------------------------------------
!
      RETURN
      END
