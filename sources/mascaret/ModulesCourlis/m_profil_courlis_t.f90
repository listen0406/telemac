Module M_PROFIL_COURLIS_T

  use M_PRECISION
  
  IMPLICIT NONE
  !------------------------------
  TYPE PROFIL_COURLIS_T
     sequence
     character(30) :: Nom ! Nom du profil
     real(DOUBLE)  :: Abs ! Abscisse absolue du profil
     real(DOUBLE)  :: delta ! Longitudinal width : Abs(i+1)-Abs(i-1)/2
     real(DOUBLE), dimension(:)  , pointer  :: X    ! Abscisse angulaire
     real(DOUBLE), dimension(:,:), pointer  :: Z    ! Cote des pts defin. les interfaces
     real(DOUBLE), dimension(:)  , pointer  :: Zref ! Point bas des interfaces
     integer :: NbPoint ! Nombre de points du profil
  END TYPE PROFIL_COURLIS_T
  !------------------------------------
End Module M_PROFIL_COURLIS_T
