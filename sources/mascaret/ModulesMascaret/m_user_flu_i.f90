!== Copyright (C) 2000-2022 EDF-CEREMA ==
!
!   This file is part of MASCARET.
!
!   MASCARET is free software: you can redistribute it and/or modify
!   it under the terms of the GNU General Public License as published by
!   the Free Software Foundation, either version 3 of the License, or
!   (at your option) any later version.
!
!   MASCARET is distributed in the hope that it will be useful,
!   but WITHOUT ANY WARRANTY; without even the implied warranty of
!   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!   GNU General Public License for more details.
!
!   You should have received a copy of the GNU General Public License
!   along with MASCARET.  If not, see <http://www.gnu.org/licenses/>
!

module M_USER_FLU_I
! *********************************************************************
! PROGICIEL : MASCARET         
!
! VERSION : V9P1                 EDF-CEREMA
! *********************************************************************

   interface

   subroutine USER_FLU(                &
               FLULOC                , &
               FLULOD                , &
               FLULOG                , &
               NSECD0                , &
               IPOS                  , &
               SINGULARITE           , &
               SD                    , &
               ZD                    , &
               HD                    , &
               QD                    , &
               PRD                   , &
               SG                    , &
               ZG                    , &
               HG                    , &
               QG                    , &
               PRG                   , &
               DZ                    , &
               ALGEO                 , &
               NMLARG                , &
               DT                    , &
               NBSECT                , &
               ERREUR                  &
               )

!***********************************************************************
!   CODE MASCARET :  CALCUL DES FLUX A PARTIR 
!                    D UN USER FORTRAN
!
!-----------------------------------------------------------------------
!                             ARGUMENTS
! .___________.____.____.______________________________________________.
! !    NOM    !TYPE!MODE!                   ROLE                       !
! !___________!____!____!______________________________________________!
! !  FLULOC   ! TR !  A ! FLUX LOCAL  CALCULE PAR ROE                  !
! !  FLULOD   ! TR !  D ! FLUX SORTANT A DROITE DU BARRAGE             !
! !  FLULOG   ! TR !  D ! FLUX RENTRANT A GAUCHE DU BARRAGE            !
! !  NSECD0   ! TR !  D ! SECTION LIMITE DROITE                        !
! !  ITYP     !  I !  D ! TYPE DOUVRAGE                                !
! !  IPOS     !  I !  D ! POSITION DU BARRAGE                          !
! !  ZDEV     !  R !  D ! COTE DE DEVERSEMENT                          !
! !  SD       !  R !  M ! ETAT A DROITE DU BARRAGE                     !
! !  ZD       !  R !    !                                              !
! !  PRD      !  R !  M !         "                                    !
! !  SG       !  R !  M ! ETAT A GAUCHE DU BARRAGE                     !
! !  ZG       !  R !    !                                              !
! !  HG       !  R !  M !         "                                    !
! !  PRG      !  R !  M !         "                                    !
! !  QG       !  R !  M !         "                                    !
! !  QD       !  R !  M !                                              !
! !  DZ       ! TR !    !                                              !
! !  ALGEO    ! TR !  M ! LARGEUR         PLANIMETREE                  !
! !  NMLARG   !  I !  D ! COTE DU FOND                                 !
! !  DT       ! TR !  M ! PAS DE TEMPS                                 !
! !  NBSECT   !  I !  A ! NOMBRE DE MAILLES                            !
! !  NMLARG   !  I !  D !                                              !
! !___________!____!____!______________________________________________!
!
!     TYPE : I (ENTIER), R (REEL), A (ALPHANUMERIQUE), T (TABLEAU)
!            L (LOGIQUE)   .. ET TYPES COMPOSES (EX : TR TABLEAU REEL)
!     MODE : D (DONNEE NON MODIFIEE), R (RESULTAT), M (DONNEE MODIFIEE)
!            A (AUXILIAIRE MODIFIE)
!
!***********************************************************************
   !============================= Declarations ===========================

   !.. Modules importes ..
   !----------------------
   use M_PRECISION
   use M_INTERPOLATION_S  ! Interpolation
   use M_PARAMETRE_C      ! GPES, W12
   use M_ERREUR_T         ! Type ERREUR_T
   use M_SINGULARITE_T    ! Type SINGULARITE_T
   use M_ALARG_I          ! Interface de la fonction ALARG
   use M_USER_T           ! Type USER_T

   !.. Declarations explicites ..
   !-----------------------------
   implicit none

   !.. Arguments ..
   !---------------
   integer     ,                   intent(in)    :: NBSECT
   ! 1ere dimension IM, 2nde dimension 2
   ! real(DOUBLE), dimension(:,:)  , intent(  out) :: FLULOC
   real(DOUBLE),                   intent(  out) :: FLULOC(NBSECT,2)
   ! 1ere dimension IM
   ! real(DOUBLE), dimension(:)    , intent(  out) :: FLULOD,FLULOG
   real(DOUBLE),                   intent(  out) :: FLULOD(NBSECT),FLULOG(NBSECT)
   integer     ,                   intent(inout) :: NSECD0
   integer     ,                   intent(in)    :: IPOS
   real(DOUBLE),                   intent(in)    :: SD,ZD, HD
   real(DOUBLE),                   intent(in)    :: PRD,DT
   real(DOUBLE),                   intent(in)    :: SG,ZG,HG
   real(DOUBLE),                   intent(in)    :: PRG
   real(DOUBLE),                   intent(in)    :: QG,QD
   real(DOUBLE), dimension(:,:)  , intent(in)    :: ALGEO
   real(DOUBLE), dimension(:)    , intent(in)    :: DZ
   integer     ,                   intent(in)    :: NMLARG
   Type(SINGULARITE_T)           , intent(inout) :: SINGULARITE
   Type(ERREUR_T)                , intent(inout) :: ERREUR

   end subroutine USER_FLU

   end interface

end module M_USER_FLU_I
