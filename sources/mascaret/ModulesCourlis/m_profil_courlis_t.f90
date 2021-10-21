Module M_PROFIL_COURLIS_T

  use M_PRECISION
  use M_PROFIL_PLAN_T
  use M_PROFIL_EVOLUTION_T
  IMPLICIT NONE
  !------------------------------
  TYPE PROFIL_COURLIS_T
     sequence
     character(30) :: Nom ! Nom du profil
     real(DOUBLE)  :: Abs ! Abscisse absolue du profil

     real(DOUBLE), dimension(:)  , pointer  :: X    ! Abscisse angulaire
     real(DOUBLE), dimension(:,:), pointer  :: Z    ! Cote des pts defin. les interfaces
     real(DOUBLE), dimension(:)  , pointer  :: Zref ! Point bas des interfaces

     real(DOUBLE), dimension(:)  , pointer  :: Frac ! Fraction multi granulo

     integer :: NbPoint ! Nombre de points du profil

  END TYPE PROFIL_COURLIS_T
  !------------------------
  TYPE(PROFIL_EVOLUTION_T) :: PROF_EVOL
  !------------------------------------
CONTAINS
  !------------------------------------
  SUBROUTINE UPDATE_PROFIL_SIMPLE (PROF_EVOL, VSED, PROFILCOURLIS)
    TYPE(PROFIL_EVOLUTION_T), INTENT(INOUT)  :: PROF_EVOL
    REAL(DOUBLE), INTENT(IN)                 :: VSED(:)
    TYPE(PROFIL_COURLIS_T), INTENT(INOUT)    :: PROFILCOURLIS(:)
    TYPE(PROFIL_SIMPLE_T), POINTER :: PROF_SIMP ! alias
    INTEGER :: NPROF, IPROF, IPOIN, I1, I2 
    REAL(DOUBLE) :: Y1, Y2, DZ
    REAL(DOUBLE), POINTER :: Z(:), ZREF(:)
    ! alias
    NPROF = PROF_EVOL%NPROF
    PROF_SIMP => PROF_EVOL%PROF_SIMP
    ! 1- SOLVE DZ AND UPDATE VSED
    CALL PROF_EVOL%SOLVE(VSED)
    ! 2- UPDATE THE COURLIS PROFIL GEOMETRY
    LOOP_PROFIL: DO IPROF = 1, NPROF
       Z    => PROFILCOURLIS(IPROF)%Z(1,:) ! the first class
       ZREF => PROFILCOURLIS(IPROF)%ZREF   ! all classes
       I1   = PROF_SIMP%ILIM(IPROF, 1)
       I2   = PROF_SIMP%ILIM(IPROF, 2)
       Y1   = PROF_SIMP%YLIM(IPROF, 1)
       Y2   = PROF_SIMP%YLIM(IPROF, 2)
       ! reset to the initial coords
       DO IPOIN = 1, SIZE(Z)
          Z(IPOIN) = PROF_EVOL%COORD(IPROF)%R(IPOIN+1,2)
       END DO
       IF (PROF_SIMP%DZ(IPROF) < 0.D0) THEN ! erosion
          DZ = - PROF_SIMP%DZ(IPROF) ! > 0: thickness
          ! modify the profil
          ZREF(1) = ZREF(1) - DZ
          LOOP_IPOIN_EROSION: DO IPOIN = I1, I2
             Z(IPOIN) = Z(IPOIN) - DZ
          END DO LOOP_IPOIN_EROSION
       ELSE ! deposition
          DZ = PROF_SIMP%DZ(IPROF) ! > 0: thickness
          ! modify the profil
          ZREF(1) = ZREF(1) + DZ
          LOOP_DEPOT_LEFT: DO IPOIN = I1-1, 1, -1 ! backward loop
             IF(Z(IPOIN) > Y1 + DZ) EXIT LOOP_DEPOT_LEFT
             Z(IPOIN) = Y1 + DZ
          END DO LOOP_DEPOT_LEFT
          LOOP_DEPOT_RIGHT: DO IPOIN = I2+1, SIZE(Z) ! forward loop
             IF(Z(IPOIN) > Y2 + DZ) EXIT LOOP_DEPOT_RIGHT
             Z(IPOIN) = Y2 + DZ
          END DO LOOP_DEPOT_RIGHT
          LOOP_DEPOT_CENTER: DO IPOIN = I1, I2
             Z(IPOIN) = Z(IPOIN) + DZ
          END DO LOOP_DEPOT_CENTER
       END IF
    END DO LOOP_PROFIL
  END SUBROUTINE UPDATE_PROFIL_SIMPLE
  !------------------------------------
End Module M_PROFIL_COURLIS_T
