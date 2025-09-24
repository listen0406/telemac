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
               DZ                    , &
               ALGEO                 , &
               NMLARG                , &
               DT                    , &
               NBSECT                , &
               ERREUR                  &
               )

!***********************************************************************
! PROGICIEL : MASCARET       
!
! VERSION : V9.1              EDF-CEREMA
!***********************************************************************
!   FONCTION : CALCUL OF FLUX FROM A USER FORTRAN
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
! !  DZ                    ! TR !  M ! Planimetric step                !
! !  ALGEO                 !  T !  M ! Table of planimetric widths     !
! !  NMLARG                !  I !  D !                                 !
! !  DT                    !  R !  D ! Time step                       !
! !  NBSECT                !  I !  A ! NOMBRE DE MAILLES               !
! !  ERREUR                !  A !  A !                                 !
! !___________!____!____!______________________________________________!
!
!     TYPE : I (ENTIER), R (REEL), A (ALPHANUMERIQUE), T (TABLEAU)
!            L (LOGIQUE)   .. ET TYPES COMPOSES (EX : TR TABLEAU REEL)
!     MODE : D (DONNEE NON MODIFIEE), R (RESULTAT), M (DONNEE MODIFIEE)
!            A (AUXILIAIRE MODIFIE)
!     ALGEO : Tableau des largeurs planimetrees
!
!***********************************************************************
!                         INSTRUCTIONS                                 !
!***********************************************************************
! 1.  This subroutine is called by SOLVRO to calculate the fluxes
!     at a user singularity.
! 2.  The user can define his own singularity by providing the 
!     calculation of the fluxes in this subroutine.
! 3.  To do this, it is necessary to calculate the flow qsing through
!     the singularity
! 4.  FLULOC, FLULOD and FLULOG are then calculated from this qsing
! 5.  The user can define his own parameters in the file 
!     user_parameter.loi and use them in this subroutine.    
! 6.  The user can use the functions GetUserVar and SetUserVar to get 
!     and set the values of the parameters.
! 7.  The user can use the functions INTERPOLATION_S and ALARG to 
!     interpolate and calculate the width of the singularity.
!
! Examples are provided in the subroutine.
!
!------------------------------------------------
! Using the functions GetUserVar and SetUserVar:
!------------------------------------------------
! To get a 'r1' real variable with the GetUserVar function, 
! use the following code:
!  CALL GetUserVar(SINGULARITE%User_Parameters, "r1",  RValue=r1)
! For an integer variable 'i1':
!  CALL GetUserVar(SINGULARITE%User_Parameters, "i1",  IValue=i1)
! For a logical variable 'l1':
!  CALL GetUserVar(SINGULARITE%User_Parameters, "l1",  LValue=l1)
! For a string variable 's1':
!  CALL GetUserVar(SINGULARITE%User_Parameters, "s1",  SValue=s1)
! For a real array 'r1':
!  CALL GetUserVar(SINGULARITE%User_Parameters, "r1",  RArray=r1)
! For an integer array 'i1':
!  CALL GetUserVar(SINGULARITE%User_Parameters, "i1",  IArray=i1)
!
! To set a 'r1' real variable with the SetUserVar function,
! use the following code:
!  CALL SetUserVar(SINGULARITE%User_Parameters, "r1",  RValue=r1)
! Same applies to integers (IValue), logicals (LValue), strings (SValue)
! and arrays (RArray, IArray)
!
!---------------------------------------------
! Flow calculation
!---------------------------------------------
! The flow calculation is done  at the end of the subroutine.
!
!   FLULOC(IPOS,1) = Qsing
!   FLULOD(IPOS)   = (Qsing**2) / SG + PRG
!   if( SD >= .1_DOUBLE ) then
!      FLULOG(IPOS) = (Qsing**2) / SD + PRD
!   else
!      FLULOG(IPOS) = PRD
!   endif
!
! Don't change it unless you know what you are doing.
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
   ! real(DOUBLE),                   intent(  out) :: SOTILD(2),SOPRIM(2)
   ! 1ere dimension IM
   ! real(DOUBLE), dimension(:)    , intent(  out) :: FLULOD,FLULOG
   real(DOUBLE),                   intent(  out) :: FLULOD(NBSECT),FLULOG(NBSECT)
   integer     ,                   intent(inout) :: NSECD0
   integer     ,                   intent(in)    :: IPOS
   real(DOUBLE),                   intent(in)    :: SD,ZD, HD, QD, PRD
   real(DOUBLE),                   intent(inout)    :: SG,ZG,HG, QG, PRG
   ! real(DOUBLE),                   intent(in)    :: CTILD
   ! real(DOUBLE),                   intent(in)    :: X(NBSECT)
   ! integer     ,                   intent(in)    :: NOEUD

   Type(SINGULARITE_T)           , intent(inout) :: SINGULARITE
   real(DOUBLE), dimension(:,:)  , intent(in)    :: ALGEO
   real(DOUBLE), dimension(:)    , intent(in)    :: DZ
   integer     ,                   intent(in)    :: NMLARG
   real(DOUBLE),                   intent(in)    :: DT
   Type (ERREUR_T)               , intent(inout) :: ERREUR

   real(DOUBLE) :: QSING ! Flow through the singularity


   !======================== EXAMPLE : WEIR =========================!
   !------------------------------------------------------------------!
   !------------------- FILE : user_parameter.loi --------------------!
   !------------------------------------------------------------------!
   !
   ! # USER parameters to do a weir singularity
   ! # 3 weir parameters
   ! I  : Epaisseur_Seuil = 1 # 1 for thick weir, 0 for thin weir
   ! R  : Zdev = 1.0 # cote du seuil
   ! R : Discharge_Coefficient = 0.8  # Coefficient of discharge
   !
   !------------------------------------------------------------------!
   !-------------------- CALCUL FLUX ---------------------------------!
   !------------------------------------------------------------------!
   ! ! Declaration of user parameters
   ! real(DOUBLE) :: ZDEV, C
   ! integer :: Epaisseur_seuil
   ! ! Declaration of local variables
   ! real(DOUBLE)   :: LDEV,HDEV,R,K,CHARGE,R1

   ! Erreur%Numero = 0

   ! ! Load user parameters
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Zdev",  RValue=ZDEV)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Discharge_Coefficient",  RValue=C)
   ! CALL GetUserVar(SINGULARITE%User_Parameters, "Epaisseur_Seuil",  IValue=Epaisseur_seuil)

   ! ! Calcul Qsing
   ! HDEV   = ZG - ZDEV
   ! LDEV   = ALARG( IPOS , HG , DZ , ALGEO , NMLARG , ERREUR )
   ! CHARGE = HDEV

   ! !      LE SEUIL EST-IL NOYE
   ! R    = ( ZD - ZDEV ) / ( ZG - ZDEV )
   ! LDEV = ALARG( IPOS , HG , DZ , ALGEO , NMLARG , ERREUR )
   ! R1   = ZD - ZDEV

   ! if( Epaisseur_seuil == 1 ) then ! Thick weir
   !    if( R > 0.8_DOUBLE ) then
   !       K = -25._DOUBLE * ( R**2 ) + 40._DOUBLE * R - 15._DOUBLE
   !    else
   !       K = 1._DOUBLE
   !    endif
   ! else ! Thin weir
   !    if( R1 > 0._DOUBLE )  then
   !       K = (1._DOUBLE -R**1.5_DOUBLE)**0.385_DOUBLE
   !    else
   !       K = 1._DOUBLE
   !    endif
   ! endif

   ! QSING = K * C * LDEV * CHARGE* dsqrt( 2._DOUBLE * GPES )  * (CHARGE)**(W12)

   ! ! Save user parameters
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "Zdev",  RValue=ZDEV)
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "Discharge_Coefficient",  RValue=C)
   ! CALL SetUserVar(SINGULARITE%User_Parameters, "Epaisseur_Seuil",  IValue=Epaisseur_seuil)

   ! ! Calcul FLUX
   ! FLULOC(IPOS,1) = Qsing
   ! FLULOD(IPOS)   = (Qsing**2) / SG + PRG
   ! if( SD >= .1_DOUBLE ) then
   !    FLULOG(IPOS) = (Qsing**2) / SD + PRD
   ! else
   !    FLULOG(IPOS) = PRD
   ! endif

   !====================== END EXAMPLE WEIR ==========================!

   !===================== EXAMPLE : RESERVOIR ========================!
   !------------------------------------------------------------------!
   !------------------- FILE : user_parameter.loi --------------------!
   !------------------------------------------------------------------!
   !
   ! R :Qout    =  0.
   ! R :ZT      =  57.0
   ! R :ZREG    =  57.0,
   ! RA:ZDISC   =  57.0, 57.13, 57.55, 57.76, 57.97, 58.18, 58.39, 58.60, 58.81, 59.02, 59.23
   ! RA:QDISC   =  0.0,  0.47,  5.47,  9.11,  13.32, 18.02, 23.15, 28.68, 34.56, 40.76, 47.27
   ! RA:ZSTOR   =  48., 49., 50., 51., 52., 53.,  54.,  55.,  56.,  57.,  58.,  59.
   ! RA:VSTOR   =  0.,  8.,  23., 46., 80., 130., 185., 250., 316., 390., 469., 550.
   !
   ! !! this VSTOR curve in 1E4
   !
   !------------------------------------------------------------------!
   !-------------------- CALCUL FLUX ---------------------------------!
   !------------------------------------------------------------------!
   ! Declaration of user parameters
   real(DOUBLE)   :: T          !Time in s
   real(DOUBLE)   :: ZINI       !Initial water level of reservoir in m
   real(DOUBLE)   :: DV         !Variation of reservoir storage, in m3
   real(DOUBLE)   :: ZT,VT      !Water level in m and storage of reservoir in (1e4)m3
   real(DOUBLE)   :: ZREG       !Water level to start regulation
   real(DOUBLE),DIMENSION(:),ALLOCATABLE :: Loi_Volume, Loi_Cote !Columns of storage curve
   real(DOUBLE),DIMENSION(:),ALLOCATABLE :: Loi_ZtoQout_Z, Loi_ZtoQout_Qout !Columns of discharge curve

   ! Declaration of local variables
   real(DOUBLE)   :: VINI        !Qin of Reservoir
   real(DOUBLE)   :: QIN        !Qin of Reservoir
   real(DOUBLE)   :: QOUT       !Qout of Reservoir
   real(DOUBLE)   :: Z2,V2      !New ater level and storage of Reservoir
   real(DOUBLE)   :: QOUT_MAX   !MAX QOUT (at water level ZT)

   ! Load user parameters
   CALL GetUserVar(SINGULARITE%User_Parameters, "T",     RValue = T)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZINI",  RValue = ZINI)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZT",    RValue = ZT)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZREG",  RValue = ZREG)
   CALL GetUserVar(SINGULARITE%User_Parameters, "VSTOR", RArray = Loi_Volume)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZSTOR", RArray = Loi_Cote)
   CALL GetUserVar(SINGULARITE%User_Parameters, "ZDISC", RArray = Loi_ZtoQout_Z)
   CALL GetUserVar(SINGULARITE%User_Parameters, "QDISC", RArray = Loi_ZtoQout_Qout)
   
   CALL GetUserVar(SINGULARITE%User_Parameters, "DV",    RValue = DV)
   ! CALL AddUserVar(SINGULARITE%User_Parameters, "DV", VarType=TYPE_REAL, RValue=DV) ! Won't do if already exist

   ! Calcul Qsing
   ! Add code to calculate QDEV

   ! Var in last time step
   QIN  = QG
   ZT = ZINI

   ! Calculation of maximun Qout at water level ZT
   IF (ZT <= ZREG) THEN
      QOUT_MAX = 0._DOUBLE
   ELSE
      call INTERPOLATION_S(   &
         QOUT_MAX            ,&
         ZT                  ,&
         1                   ,&
         Loi_ZtoQout_Z       ,&
         Loi_ZtoQout_Qout    ,&
         SIZE(Loi_ZtoQout_Z) ,&
         Erreur               &
                              )
   ENDIF

   !--------------------------------------------------------
   !---------Calc Qout at current time step (QOUT)---------
   !--------------------------------------------------------
   IF (ZT - ZREG <= -EPS2) THEN
      QOUT = 0._DOUBLE
   ELSEIF (abs(ZT - ZREG) < EPS2) THEN
      IF (QIN <= QOUT_MAX) THEN
         QOUT = QIN ! Keep the water level
      ELSE
         QOUT = QOUT_MAX
      ENDIF
   ELSEIF (ZT - ZREG >= EPS2) THEN
      QOUT = QOUT_MAX
   ENDIF
   ! IF (ZG - ZREG <= -EPS2) THEN
   !    QOUT = 0._DOUBLE
   ! ELSEIF (abs(ZG - ZREG) < EPS2) THEN
   !    IF (QIN < QOUT_MAX) THEN
   !       QOUT = QIN ! Keep the water level
   !    ELSE
   !       QOUT = QOUT_MAX
   !    ENDIF
   ! ELSEIF (ZG - ZREG >= EPS2) THEN
   !    QOUT = QOUT_MAX
   ! ENDIF

   !---------------------------------------------------
   !---------CALCULATE THE CURRENT WATER LEVEL---------
   !---------------------------------------------------
   CALL INTERPOLATION_S(  & ! Z to V
         VT             , &
         ZT             , &
         1              , &
         Loi_Cote       , &
         Loi_Volume     , &
         SIZE(Loi_Cote) , &
         Erreur           &
                           )
   CALL INTERPOLATION_S(  & ! Z to V
         VINI           , &
         ZINI           , &
         1              , &
         Loi_Cote       , &
         Loi_Volume     , &
         SIZE(Loi_Cote) , &
         Erreur           &
                           )
   DV = (QIN - QOUT) * DT
   V2 = (VINI*1.D4 + DV)*1.D-4 ! Unit conversion for curve
   CALL INTERPOLATION_S(  & ! V to Z
      Z2                , &
      V2                , &
      1                 , &
      Loi_Volume        , &
      Loi_Cote          , &
      SIZE(Loi_Volume)  , &
      Erreur              &
                           )

   ! SAVING THE CURRENT VOLUME AND WATER LEVEL FOR NEXT LOOP
   T = T + DT
   CALL SetUserVar(SINGULARITE%User_Parameters, "T",  RValue=T)
   CALL SetUserVar(SINGULARITE%User_Parameters, "ZT", RValue=Z2)
   CALL SetUserVar(SINGULARITE%User_Parameters, "ZINI", RValue=Z2)
   CALL SetUserVar(SINGULARITE%User_Parameters, "DV", RValue=DV)

   ! DEBUG INFORMATION
   WRITE(*,*) "  "
   WRITE(*,*) "DV=",DV
   write(*,*) "T=",T
   WRITE(*,*) "water level at reservoir tail ZG=",ZG
   WRITE(*,*) "water level of reservoir      ZT=",ZT,"-> storage VT=",VT
   WRITE(*,*) "Qin=",QIN,"Qout=",QOUT,"( MAX Qout=",QOUT_MAX
   WRITE(*,*) "new water level of reservoir  Z2=",Z2,"<- storage V2=",V2

   ! Calcul FLUX
   IF ( QOUT >= 0._DOUBLE ) THEN
      !!!FLULOC(IPOS,1) = QOUT ! Flux Roe
      FLULOC(IPOS-1,1) = QIN
      FLULOC(IPOS,1) = QOUT
      !!!FLULOD(IPOS)   = (QOUT**2) / SG + PRG ! Discharge Flux
      FLULOD(IPOS)   = (QOUT**2) / SG + PRG
      FLULOD(IPOS-1)   = (QIN**2) / SG + PRG
      ! Inflow Flux
      IF( SD >= .1_DOUBLE ) then ! no-dry section
         !!!FLULOG(IPOS) = (QOUT**2) / SD + PRD
         FLULOG(IPOS) = (QOUT**2) / SD + PRD
         FLULOG(IPOS-1) = (QIN**2) / SD + PRD
      ELSE
         FLULOG(IPOS) = PRD
      ENDIF
   ELSE ! "NO FLOW" through the REVERVOIR
      FLULOD(IPOS)   = -( QG**2 ) / SG + PRG
      FLULOG (IPOS)  = PRD
      FLULOC(IPOS,1) = 0._DOUBLE
      FLULOC(IPOS,2) = 0._DOUBLE
   ENDIF ! "NO FLOW" condition

   ZG = Z2


   ! SOTILD(1) = -2._DOUBLE * QIN
   ! PRINT*,"SOTILD(1)", SOTILD(1)
   ! PRINT*,"CTILD", CTILD
   ! PRINT*,"SD, SG", SD, SG
   ! PRINT*,"NOEUD", NOEUD
   ! PRINT*,"IPOS", IPOS
   ! PRINT*,"X(IPOS+1), X(IPOS)",X(IPOS+1),X(IPOS)
   ! SOTILD(2) = -2._DOUBLE *(SD - SG) / ( X(IPOS+1) - X(IPOS) ) * CTILD * CTILD
   ! PRINT*,"SOTILD(2)", SOTILD(2)
   ! SOPRIM(1) = 0._DOUBLE
   ! SOPRIM(2) = -PRG + PRD
   ! PRINT*,"SOPRIM(2)",SOPRIM(2)

   !FLULOC(IPOS,2) = FLULOC(IPOS,2) -PRG +PRD
   ! ref: FLUSOC(I,1) = SOPRIM(1) = 0
   ! ref: FLUSOC(I,1) = SOPRIM(2) = -PRG +PRD

  !==================== END EXAMPLE RESERVOIR ========================!

  return

end subroutine USER_FLU
