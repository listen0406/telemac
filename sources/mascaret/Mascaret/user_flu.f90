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
               DT                   , &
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
   use M_USER_T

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
   real(DOUBLE)   :: QDEV


   !character(132) :: !arbredappel_old ! arbre d'appel precedent

   !============================= Instructions ===========================

   ! TEST JOHAN
   ! FILE :
   !
   ! # USER LAW
   ! # TABLEAU
   ! RA : Cote = 11.5, 12.5, 13.5, 14.5
   ! RA : Q = 0.0, 500.0, 1000.0, 1500.0
   ! # PARAMETRES
   ! I  : C1 = 10.0
   ! S  : Etude = "Nom de l etude"
   ! R  : C2 = 5.2
   !
   !-----------------------------------------------------------------------------
   !.. Variables user .. An example for get and set user variables
   !-----------------------------------------------------------------------------
   ! real(DOUBLE) :: C2
   ! integer :: C1
   ! real(DOUBLE), DIMENSION(:), ALLOCATABLE  :: Cote, Q
   ! character(len=100)          ::Etude


   ! Erreur%Numero = 0

   ! GET USER VARIABLES
   !--------------------
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Q",  RArray=Q)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Cote",  RArray=Cote)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "C1",  IValue=C1)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "C2",   RValue=C2)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Etude",  SValue=Etude)

   ! print *, "Q = ", Q
   ! print *, "Cote = ", Cote
   ! print *, "C1 = ", C1
   ! print *, "Etude = ", Etude
   ! print *, "C2 = ", C2

   ! SET USER VARIABLES
   !--------------------
   ! Q = [1.0, 2.0, 3.0]
   ! Cote = [1.0, 2.0, 3.0]
   ! C1 = 1 
   ! Etude = "Etude"
   ! C2 = 1.0

   ! CALL SetUserVar(SINGULARITE%User_Parameters, "Q",  RArray=Q)
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "Cote",  RArray=Cote)
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "C1",  IValue=C1)
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "C2",   RValue=C2)
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "Etude",  SValue=Etude)


   ! ! Verify that the values have been set
   ! !--------------------
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Q",  RArray=Q)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Cote",  RArray=Cote)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "C1",  IValue=C1)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "C2",   RValue=C2)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Etude",  SValue=Etude)

   ! print *, "Q = ", Q
   ! print *, "Cote = ", Cote
   ! print *, "C1 = ", C1
   ! print *, "Etude = ", Etude
   ! print *, "C2 = ", C2

   !-----------------------------------------------------------------------------
   !.. Variables user .. Example ends
   !-----------------------------------------------------------------------------

   !-----------------------------------------------------------------------------
   !.. Variables user for a reservoir ..
   !-----------------------------------------------------------------------------

   real(DOUBLE) :: Qout,ZT,VT !ZREG
   real(DOUBLE), DIMENSION(:), ALLOCATABLE  :: ZDISC, QDISC, ZSTOR, VSTOR
   Erreur%Numero = 0
   !--------------------
   ! GET USER VARIABLES
   !--------------------
   CALL GetUserVar(SINGULARITE%User_Parameters, "Qout",  RValue=Qout)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZT",    RValue=ZT)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZREG",  RValue=ZREG)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZDISC", RArray=ZDISC)
   CALL GetUserVar(SINGULARITE%User_Parameters, "QDISC", RArray=QDISC)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZSTOR", RArray=ZSTOR)
   CALL GetUserVar(SINGULARITE%User_Parameters, "VSTOR", RArray=VSTOR)

   print *, "--------------------GET USER VARIABLES--------------------"
   print *, "Qout  = ", Qout
   print *, "ZT    = ", ZT
   print *, "ZREG  = ", ZREG
   print *, "ZDISC = ", ZDISC
   print *, "QDISC = ", QDISC
   print *, "ZSTOR = ", ZSTOR
   print *, "VSTOR = ", VSTOR

   !--------------------
   ! Calculation of QDEV
   !--------------------
   ! Q = CALL GetUserVar(SINGULARITE%User_Parameters, "Q", TYPE_REAL, &
   !        RValue)
   ! Var in last time step
   QIN1  = QG
   QOUT1 = Qout
   Z1    = ZT

   ! Calculation of volume by V(Z) curve
   CALL AddUserVar(SINGULARITE%User_Parameters, "VT", VarType=TYPE_REAL, RValue=VT) ! Won't do if already exist
   CALL INTERPOLATION_S(  &
         VT             , &
         ZT             , &
         1              , &
         ZSTOR          , &
         VSTOR          , &
         SIZE(ZSTOR)    , &
         Erreur           &
                           )
   CALL SetUserVar(SINGULARITE%User_Parameters, "VT", RValue=VT)
   print *, "VT    = ", VT
   V1 = VT

   ! Calculation of maximun Qout at water level Z1
   call INTERPOLATION_S(  &
      QOUT_MAX           ,&
      Z1                 ,&
      1                  ,&
      ZDISC              ,&
      QDISC              ,&
      SIZE(ZDISC)        ,&
      Erreur              &
                           )
   print *, "QOUT_MAX    = ", QOUT_MAX

   ! Calc Qout at current time step (Qout2)
   IF (Z1 - ZREG <= -EPS2) THEN
      QOUT2 = 0._DOUBLE
   ELSEIF (abs(Z1 - ZREG) < EPS2) THEN
      IF (QIN1 < QOUT_MAX) THEN
         QOUT2 = 2*QIN1 - QOUT1 ! Keep the water level
      ELSE
         QOUT2 = QOUT_MAX
      ENDIF

   ELSEIF (Z1 - ZREG >= EPS2) THEN
      QOUT2 = QOUT_MAX
   ENDIF

   CALL SetUserVar(SINGULARITE%User_Parameters, "Qout", RValue=QOUT2)
   print *, "Qout    = ", Qout
   QDEV = QOUT2

   ! GET THE CURRENT WATER VOLUME curve in 1E4
   V2 = V1*1.D4 + (QIN1 - (QOUT1 + QOUT2) / 2._DOUBLE) * DT
   print *, "V2    = ", V2
   print *, "DT    = ", DT

   ! GET THE CURRENT WATER LEVEL
   call INTERPOLATION_S( &
      Z2               , &
      V2*1.D-4         , & ! curve in 1E4
      1                , &
      VSTOR            , &
      ZSTOR            , &
      SIZE(ZSTOR)      , &
      Erreur             &
                        )
   print *, "Z2    = ", Z2

   ! SAVING THE CURRENT VOLUME AND WATER LEVEL FOR NEXT LOOP
   CALL SetUserVar(SINGULARITE%User_Parameters, "VT", RValue=V2)
   CALL SetUserVar(SINGULARITE%User_Parameters, "ZT", RValue=Z2)
   print *, "Save new volume and level of the reservoir  "

   IF ( QDEV >= 0._DOUBLE ) THEN
      ! TODO validation of all these flux 
      print *, "QDEV >= 0._DOUBLE  "
      print *, "(IPOS)    = ", IPOS
      print *, "FLULOC(IPOS,1)    = ", FLULOC(IPOS,1)
      FLULOC(IPOS,1) = QDEV ! Flux Roe
      
      print *, "FLULOC(IPOS,1)    = ", FLULOC(IPOS,1)
      FLULOD(IPOS)   = (QDEV**2) / SG + PRG ! Upstream Flux
      
      print *, "FLULOD    = ", FLULOD
      ! Downstream Flux
      IF( SD >= .1_DOUBLE ) then ! no-dry section
         print *, "SD >= .1_DOUBLE"
         QIN2 = (V2-V1)*1.D4/DT ! curve in 1E4
         !FLULOG(IPOS) = (QDEV**2) / SD + PRD
         !FLULOG(IPOS) = (QIN2**2) / SD + PRD
         FLULOG(IPOS) = QIN2
         
         print *, "FLULOG    = ", FLULOG
      ELSE
         print *, "SD < .1_DOUBLE"
         FLULOG(IPOS) = PRD
         
      ENDIF

   ELSE ! "NO FLOW" through the REVERVOIR
      print *, "QDEV < 0._DOUBLE  "
      FLULOD(IPOS)   = -( QG**2 ) / SG + PRG
      FLULOG (IPOS)  = PRD
      FLULOC(IPOS,1) = 0._DOUBLE
      FLULOC(IPOS,2) = 0._DOUBLE
   ENDIF ! "NO FLOW" condition

  !------------------
  ! Fin du traitement
  !------------------

  !Erreur%arbredappel = !arbredappel_old

  return

end subroutine USER_FLU
