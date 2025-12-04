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

subroutine  FLUGATE(                 &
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
! PROGICIEL : MASCARET       
!
! VERSION : V9.1              EDF-CEREMA
!***********************************************************************
!   FONCTION :  Calculuation of Flux through an Orifice
!
!-----------------------------------------------------------------------
!                             ARGUMENTS
! .________________________.____.____._________________________________.
! !           NOM          !TYPE!MODE!             ROLE                !
! !________________________!____!____!_________________________________!
! !  FLULOC                ! TR !  A ! Local flux calculated by Roe    !
! !  FLULOD                ! TR !  D ! Outflow to right of singularity !
! !  FLULOG                ! TR !  D ! Inflow to left of singularity   !
! !  NSECD0                ! TR !  D ! Right limit section             !
! !  IPOS                  !  I !  D ! Singularity position            !
! !  ZDEV                  !  R !  D ! Discharge level                 !
! !  ZINF                  !  R !  D ! Bottom level of orifice         !
! !  ZSUP                  !  R !  D ! Top level of orifice            !
! !  Weir_thickness        !  I !  D ! Weir thickness                  !
!!   Gate_Law              !  I !  D ! Law of discharge orifice        !
! !  Width_Orifice         !  R !  D ! With of the orifice             ! 
! !  SD                    !  R !  M ! Condition to the right          !
! !  ZD                    !  R !    !   of the singularity            !
! !  PRD                   !  R !  M !         "                       !
! !  SG                    !  R !  M ! Condition to the left           !
! !  ZG                    !  R !    !   of the singularity            !
! !  HG                    !  R !  M !         "                       !
! !  PRG                   !  R !  M !         "                       !
! !  QG                    !  R !  M !         "                       !
! !  QD                    !  R !  M !                                 !
! !  Discharge_Coefficient ! TR !  D ! Discharge coefficient           !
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
   real(DOUBLE),                   intent(in)    :: SD,ZD, QD, PRD
   real(DOUBLE),                   intent(in)    :: SG,ZG,HG, PRG, QG
   Type (ERREUR_T)               , intent(inout) :: ERREUR

   !.. Variables locales ..
   !-----------------------
   real(DOUBLE)   :: Q_sing, opening_gate
   real(DOUBLE)   :: Z_upstream  , H_upstream  , Velocity_Upstream
   real(DOUBLE)   :: Z_downstream, H_downstream, Velocity_Downstream
   real(DOUBLE)   :: R, K, CH
   real(DOUBLE)   :: flow_direction

   !.. Intrinsic Functions .. 
   intrinsic DSQRT

   !character(132) :: !arbredappel_old ! arbre d'appel precedent

   !============================= Instructions ===========================

   Erreur%Numero = 0
   !arbredappel_old    = trim(!Erreur%arbredappel)
   !Erreur%arbredappel = trim(!Erreur%arbredappel)//'=>FLUGATE'

   opening_gate = ZSUP - ZINF ! gate's openings
   IF( ZG >= ZD ) THEN
      Z_upstream  = ZG
      Z_downstream  = ZD
      Velocity_Upstream  = QG / SG
      Velocity_Downstream  = QD / SD
      flow_direction = 1.0_DOUBLE
   ELSE
      Z_upstream  = ZD
      Z_downstream  = ZG
      Velocity_Upstream  = QD / SD
      Velocity_Downstream  = QG / SG
      flow_direction = -1.0_DOUBLE
   ENDIF
   
   H_upstream = Z_upstream - ZINF
   H_downstream  = Z_downstream - ZINF

   IF ( H_upstream >= EPS3 ) THEN ! "NO FLOW" condition

      IF (Gate_Law == 2) THEN  ! GATE LAW 2
         ! Fixed discharge coeffcients
         ! weir with free flow  
         IF( (opening_gate / H_upstream > 0.65_DOUBLE) .and. &
             (H_downstream / H_upstream < 0.7_DOUBLE) )THEN
            Q_sing = Discharge_Coefficient(1) * Width_Orifice * &
                   DSQRT(2._DOUBLE * GPES) * H_upstream**1.5_DOUBLE

         ! weir drowned 
         ELSEIF( (opening_gate / H_upstream > 0.65_DOUBLE) .and. &
                 (H_downstream / H_upstream >= 0.7_DOUBLE) )THEN
            Q_sing = Discharge_Coefficient(2) * Width_Orifice * &
                   H_downstream * DSQRT(2._DOUBLE * GPES * (Z_upstream - Z_downstream))

         ! orifice  with free flow 
         ELSEIF( (opening_gate / H_upstream <= 0.65_DOUBLE) .and. &
                (H_downstream <= opening_gate) )THEN
            Q_sing = Discharge_Coefficient(3) * Width_Orifice * &
                   opening_gate * dsqrt( 2._DOUBLE * GPES) * &
                   (H_upstream - 0.05_DOUBLE * opening_gate)**(W12)

         ! orifice  drowned
         ELSEIF( (opening_gate / H_upstream <= 0.65_DOUBLE) .and. &
                 (H_downstream > opening_gate) )THEN
            Q_sing = Discharge_Coefficient(4) * Width_Orifice * &
                   opening_gate * dsqrt( 2._DOUBLE * GPES) * &
                   (Z_upstream - Z_downstream)**(W12)
         ENDIF

      ELSE ! Default GATE LAW

         IF( ( H_downstream < opening_gate ) .and. &
             ( H_upstream < 1.5_DOUBLE * opening_gate ) ) THEN
            ! weir
            R = H_downstream / H_upstream
            IF( (Weir_thickness == 0) .and. (H_downstream > 0) )THEN
               ! weir drowned thick
               K = (1._DOUBLE-R**1.5)**0.385_DOUBLE
            ELSEIF( (Weir_thickness == 1) .and. (R > 0.8_DOUBLE) )THEN
               ! weir drowned thin
               K = -25._DOUBLE * R**2 + 40._DOUBLE * R - 15._DOUBLE
            ELSE
               ! weir with free flow
               K = 1._DOUBLE
            ENDIF
            CH = H_upstream + ( Velocity_Upstream**2 ) / ( 2 * GPES )
            Q_sing = K*Discharge_Coefficient(1)  * Width_Orifice * &
            DSQRT( 2._DOUBLE * GPES ) * (CH)**1.5
            
         ELSE  
         
            ! orifice
            IF( H_downstream > opening_gate ) THEN  
               ! orifice  drowned
               Q_sing = Discharge_Coefficient(1) * Width_Orifice * opening_gate * &
               DSQRT( 2._DOUBLE * GPES )  * DSQRT( H_upstream - H_downstream )
            ELSE 
               ! orifice  with free flow 
               Q_sing = Discharge_Coefficient(1)  * Width_Orifice * opening_gate * &
               DSQRT( 2._DOUBLE * GPES) * DSQRT( H_upstream - 0.05_DOUBLE * opening_gate )
            ENDIF
         ENDIF
      ENDIF ! GATE LAW

      Q_sing = flow_direction * Q_sing  ! Flow direction

      ! LOCAL FLUX CALCULATION
      FLULOC(IPOS,1) = Q_sing ! Flux Roe
      FLULOD(IPOS)   = (Q_sing**2) / SG + PRG ! Upstream Flux
      IF( SD >= .1_DOUBLE ) then ! no-dry section
         FLULOG(IPOS) = (Q_sing**2) / SD + PRD ! Downstream Flux
      ELSE
         FLULOG(IPOS) = PRD
      ENDIF
   ELSE ! "NO FLOW" through the gate
      FLULOD(IPOS)   = -( QG**2 ) / SG + PRG
      FLULOG (IPOS)  = PRD
      FLULOC(IPOS,1) = 0._DOUBLE
      FLULOC(IPOS,2) = 0._DOUBLE
   ENDIF ! "NO FLOW" condition
 
  !Erreur%arbredappel = !arbredappel_old

  return

end subroutine FLUGATE