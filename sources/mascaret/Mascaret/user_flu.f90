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


subroutine  USER_FLU(                 &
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
               ERREUR                  &
               )

!***********************************************************************
! PROGICIEL : MASCARET       
!
! VERSION : V9.1              EDF-CEREMA
!***********************************************************************
!   FONCTION : CALCUL DES FLUX A PARTIR 
!              D UN USER FORTRAN
!
!-----------------------------------------------------------------------
!                             ARGUMENTS
! .________________________.____.____._________________________________.
! !           NOM          !TYPE!MODE!             ROLE                !
! !________________________!____!____!_________________________________!
! !  FLULOC                ! TR !  A ! Local flux calculated by Roe    !
! !  FLULOD                ! TR !  R ! Outflow to right of singularity !
! !  FLULOG                ! TR !  R ! Inflow to left of singularity   !
! !  NSECD0                ! TR !  M ! Right limit section             !
! !  IPOS                  !  I !  D ! Singularity position            !
! !  SINGULARITE           !  T !  M ! Singularity data                !
! !  SD                    !  R !  D !       "------------------       !
! !  ZD                    !  R !  D !        Condition                !
! !  HD                    !  R !  D !        to the right             !
! !  QD                    !  R !  D !        of the singularity       !
! !  PRD                   !  R !  D !        ------------------"      !
! !  SG                    !  R !  D !       "------------------       !
! !  ZG                    !  R !  D !        Condition                !
! !  HG                    !  R !  D !        to the left              !
! !  QG                    !  R !  D !        of the singularity       !
! !  PRG                   !  R !  D !        ------------------"      !
! !  ERREUR                !  A !  A !                                 !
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
   use M_SINGULARITE_T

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
   real(DOUBLE),                   intent(in)    :: SD,ZD, HD, QD, PRD
   real(DOUBLE),                   intent(in)    :: SG,ZG,HG, QG, PRG

   Type(SINGULARITE_T)           , intent(inout) :: SINGULARITE
   Type (ERREUR_T)               , intent(inout) :: ERREUR

   !.. Variables locales ..
   !-----------------------
   real(DOUBLE)   :: QIN1,QOUT1 !Qin and Qout of Reservoir at last time
   real(DOUBLE)   :: QIN2,QOUT2 !Qin and Qout of Reservoir at current time
   real(DOUBLE)   :: Z1,V1      !Water level and storage of Reservoir at last time
   real(DOUBLE)   :: Z2,V2      !Water level and storage of Reservoir at current time
   real(DOUBLE)   :: ZREG       !Water level to start regulation
   real(DOUBLE)   :: DT         !Time step
   real(DOUBLE)   :: QOUT_MAX   !MAX QOUT (at water level Z1)


   !character(132) :: !arbredappel_old ! arbre d'appel precedent

   !============================= Instructions ===========================

   Erreur%Numero = 0
   !arbredappel_old    = trim(!Erreur%arbredappel)
   !Erreur%arbredappel = trim(!Erreur%arbredappel)//'=>FLUGATE'

   !Add code to calculate QDEV
! Q = CALL GetUserVar(SINGULARITE%User_Parameters, "Q", TYPE_REAL, &
!        RValue)
   !Var in last time step
   ! QIN1 = QG
   ! IF (num_pas == 0) THEN
   !    QOUT1 = 0._DOUBLE
   !    Z1    = 0._DOUBLE
   !    V1    = 0._DOUBLE
   !    call INTERPOLATION_S              ( &
   !          VR0                         , &
   !          Z0                         , &
   !          1                            , &
   !          Loi_Cote                     , &
   !          Loi_Volume                   , &
   !          nb_point                     , &
   !          Erreur                         &
   !                                        )
   ! ELSE
   !    QOUT1 = SINGULARITE%QOUT
   !    Z1 = SINGULARITE%ZT
   !    V1 = SINGULARITE%VT
   ! ENDIF

   ! !Calc max Qout at water level Z1
   ! call INTERPOLATION_S    ( &
   !    QOUT_MAX              ,&
   !    Z1                    ,&
   !    1                     ,&
   !    Loi_ZtoQout_Z         ,&
   !    Loi_ZtoQout_Qout      ,&
   !    nb_point              ,&
   !    Erreur                ,&
   ! )
   
   ! !Calc Qout at current time step
   ! IF (Z1 - ZREG <= -EPS2) THEN
   !    QOUT2 = 0._DOUBLE
   ! ELSEIF (abs(Z1 - ZREG) < EPS2) THEN
   !    IF (QIN1 < QOUT_MAX) THEN
   !       QOUT2 = 2*QIN1 - QOUT1 !Keep water level
   !    ELSE
   !       QOUT2 = QOUT_MAX
   !    ENDIF

   ! ELSEIF (Z1 - ZREG >= EPS2) THEN
   !    QOUT2 = QOUT_MAX
   ! ENDIF

   ! SINGULARITE(IB)%QOUT = QOUT2

   ! !GET THE CURRENT WATER VOLUME
   ! V2 = V1 + (QIN1 - (QOUT1 + QOUT2) / 2.DOUBLE) * DT

   ! !GET THE CURRENT WATER LEVEL
   ! call INTERPOLATION_S              ( &
   ! Z1                         , &
   ! VREV                         , &
   ! 1                            , &
   ! Loi_Volume                   , &
   ! Loi_Cote                     , &
   ! nb_point                     , &
   ! Erreur                         &
   !                               )

   ! !SAVING THE CURRENT VOLUME AND WATER LEVEL FOR NEXT LOOP
   ! SINGULARITE(IB)%VT = V2
   ! SINGULARITE(IB)%ZT = Z1


   

   ! IF ( QDEV >= 0._DOUBLE ) THEN
   !    ! TODO validation of all these flux 
   !    FLULOC(IPOS,1) = QDEV ! Flux Roe
   !    FLULOD(IPOS)   = (QDEV**2) / SG + PRG ! Upstream Flux
   !    ! Downstream Flux
   !    IF( SD >= .1_DOUBLE ) then ! no-dry section
   !       FLULOG(IPOS) = (QDEV**2) / SD + PRD
   !    ELSE
   !       FLULOG(IPOS) = PRD
   !    ENDIF

   ! ELSE ! "NO FLOW" through the REVERVOIR
   !    FLULOD(IPOS)   = -( QG**2 ) / SG + PRG
   !    FLULOG (IPOS)  = PRD
   !    FLULOC(IPOS,1) = 0._DOUBLE
   !    FLULOC(IPOS,2) = 0._DOUBLE
   ! ENDIF ! "NO FLOW" condition

  !------------------
  ! Fin du traitement
  !------------------

  !Erreur%arbredappel = !arbredappel_old

  return

end subroutine USER_FLU
