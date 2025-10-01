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

module M_FLUGATE_I
! *********************************************************************
! PROGICIEL : MASCARET        
!
! VERSION : V9P1R0                EDF-CEREMA
! *********************************************************************

   interface

   subroutine FLUGATE(                 &
               FLULOC                , &
               FLULOD                , &
               FLULOG                , &
               NSECD0                , &
               IPOS                  , &
               ZDEV                  , &
               ZINF                  , & 
               ZSUP                  , & 
               Weir_thickness        , &
               Gate_Law              , &
               Discharge_Coefficient , &
               Width_Orifice         , &
               SD                    , &
               ZD                    , &
               PRD                   , &
               SG                    , &
               ZG                    , &
               HG                    , &
               PRG                   , &
               QG                    , &
               QD                    , &
               ERREUR                  &
               )

!***********************************************************************
!   CODE MASCARET: Calculuation of Flux through an Orifice 
!
!-----------------------------------------------------------------------
!                             ARGUMENTS
! .___________.____.____.______________________________________________.
! !    NOM            !TYPE!MODE!               ROLE                   !
! !___________________!____!____!______________________________________!
! !  FLULOC           ! TR !  A ! Local flux calculated by Roe         !
! !  FLULOD           ! TR !  D ! Outflow to right of singularity      !
! !  FLULOG           ! TR !  D ! Inflow to left of singularity        !
! !  NSECD0           ! TR !  D ! Right limit section                  !
! !  IPOS             !  I !  D ! Singularity position                 !
! !  ZDEV             !  R !  D ! Discharge level                      !
! !  ZINF             !  R !  D ! Bottom level of orifice              !
! !  ZSUP             !  R !  D ! Top level of orifice                 !
! !  Epaisseur_Seuil  !  I !  D ! Weir thickness                       !
! !  Gate_Law         !  I !  D ! Law of discharge orifice             !
! !  Width_Orifice    !  R !  D ! With of the gate                     ! 
! !  SD               !  R !  M ! Condition to the right               !
! !  ZD               !  R !    !   of the singularity                 !
! !  PRD              !  R !  M !         "                            !
! !  SG               !  R !  M ! Condition to the left                !
! !  ZG               !  R !    !   of the singularity                 !
! !  HG               !  R !  M !         "                            !
! !  PRG              !  R !  M !         "                            !
! !  QG               !  R !  M !         "                            !
! !  QD               !  R !  M !                                      !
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
   use M_PARAMETRE_C ! EPS3
   use M_ERREUR_T    ! Type ERREUR_T

   !.. Declarations explicites ..
   !-----------------------------
   implicit none

   !.. Arguments ..
   !---------------
   ! 1ere dimension IM, 2nde dimension 2
   real(DOUBLE), dimension(:,:)  , intent(  out) :: FLULOC
   ! 1ere dimension IM
   real(DOUBLE), dimension(:)    , intent(  out) :: FLULOD,FLULOG
   integer     ,                   intent(inout) :: NSECD0
   integer     ,                   intent(in)    :: IPOS
   integer     ,                   intent(in)    :: Weir_thickness
   integer     ,                   intent(in)    :: Gate_Law
   real(DOUBLE), dimension(:)    , intent(in)    :: Discharge_Coefficient
   real(DOUBLE),                   intent(in)    :: Width_Orifice
   real(DOUBLE),                   intent(inout) :: ZDEV
   real(DOUBLE),                   intent(in)    :: ZINF, ZSUP
   real(DOUBLE),                   intent(in)    :: SD,ZD
   real(DOUBLE),                   intent(in)    :: PRD
   real(DOUBLE),                   intent(in)    :: SG,ZG,HG
   real(DOUBLE),                   intent(in)    :: PRG
   real(DOUBLE),                   intent(in)    :: QG,QD
   Type (ERREUR_T)               , intent(inout) :: ERREUR

   end subroutine FLUGATE

   end interface

end module M_FLUGATE_I
