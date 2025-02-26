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
subroutine LEC_USER(            &
            User_Parameters   , & ! User Parameters
            Fichier           , & ! Fichier contenant la loi
            impression_hydrau , & ! Flag d'impression de la loi
            UniteListing      , & ! Unite logique fichier listing
            Erreur              & ! Erreur
                )

! *********************************************************************
! PROGICIEL : MASCARET       
!
! VERSION : V8P4R0                EDF-CEREMA
! *********************************************************************
!
!  FONCTION : LECTURE DES FICHIERS DE DONNEES USER
!  --------
!
!----------------------------------------------------------------------------
!
!   FICHIERS ENTREE/SORTIE :       - Fichier listing (UniteListing)
!   ----------------------         - Fichier des lois
!
!   SOUS-PROGRAMME(S) APPELANT(S) : - LEC_LOI
!   -----------------------------
!   SOUS-PROGRAMME(S) APPELE(S)   : - LIRE_CHAINE_S
!   ---------------------------
!   COMMENTAIRES :
!   ------------
!
!   DOCUMENTATION EXTERNE :
!   ---------------------
!
!***********************************************************************

!============================= Declarations ============================
use M_PRECISION
use M_PARAMETRE_C
use M_ERREUR_T            ! Definition du type ERREUR_T
use M_FICHIER_T           ! Definition du type FICHIER_T
use M_USER_T              ! Definition du type USER_T
use M_MESSAGE_C           ! Definition des messages d'erreur
use M_CONSTANTES_CALCUL_C ! Constantes LIMNIGRAMME, HYDROGRAMME, etc.
use M_TRAITER_ERREUR_I    ! Inteface generique de gestion des erreurs
use M_LIRE_CHAINE_S       ! Lecture des lignes commentaires



!.. Declarations explicites ..
implicit none

!.. Arguments ..
type(USER_T)                 , intent(inout) :: User_Parameters
type(FICHIER_T)              , intent(in   ) :: fichier
logical                      , intent(in   ) :: impression_hydrau
integer                      , intent(in   ) :: UniteListing
type(ERREUR_T) ,               intent(inout) :: Erreur

!.. Constantes ..
! Chaine caractere pour identifier les lignes de commentaire
! dans l'en-tete du fichier
character(1), parameter :: CHAINE_COMMENTAIRE = '#'
integer     , parameter :: LEN_CHAINE = 256

!.. Variables locales ..
integer                                 :: ul           ! Unite logique du fichier
integer                                 :: retour       ! Code de retour de la fonction read
character(LEN_CHAINE)                   :: chaine       ! Chaine contenant une ligne du fichier
character(len=100)                      :: VarName
integer                                 :: VarType  
character(len=256)                      :: VarValue
integer                                 :: colon_pos, eq_pos
real(DOUBLE)                            :: RValue
integer                                 :: IValue
logical                                 :: LValue
character(len=100)                      :: SValue
real(DOUBLE), dimension(:), allocatable :: RArray
integer     , dimension(:), allocatable :: IArray
integer                                 :: n, i, ios


!============================ Commentaires ============================
! Description du fichier lu :
!----------------------------
! Toute ligne de commentaire commence par le caractere "#"
!
!    Exemple :
!   # commentaire
!   R : Qout    =  0.
!   R : ZT      =  57.0
!   R : ZREG    =  57.0
!   I : NREG    =  1
!   RA: ZDISC   =  57.0,57.13,57.55,57.76
!    ...
!============================ Instructions ==============================

Erreur%Numero      = 0
retour = 0

! ---------------------------
! Opening the file to be read
! ---------------------------

open(unit=fichier%Unite, file=fichier%Nom, access='SEQUENTIAL', &
     action='READ', form='FORMATTED', iostat=retour, &
     position='rewind', status='OLD')
IF( retour /= 0 ) THEN
    Erreur%Numero = 3
    Erreur%ft   = err_3
    Erreur%ft_c = err_3c
    call TRAITER_ERREUR(Erreur, fichier%Nom)
    return
ENDIF

ul = fichier%Unite

! -----------------------------------
! !  Reading parameters from the file
! -----------------------------------
rewind (ul)

DO while( retour == 0 )
    call LIRE_CHAINE_S( chaine , Fichier , CHAINE_COMMENTAIRE , retour )
    if( retour /= 0 ) then
        if ( retour == -1 ) exit
        Erreur%Numero = 380 ! TODO verifier code error
        Erreur%ft     = err_380
        Erreur%ft_c   = err_380c
        call TRAITER_ERREUR(Erreur, Fichier%Nom)
        return
    end if

    ! Find separator positions
    colon_pos = INDEX(chaine, ":")
    eq_pos = INDEX(chaine, "=")

    if (colon_pos == 0 .or. eq_pos == 0) cycle  ! Skip invalid line

    ! Identify the type
    select case (trim(adjustl(chaine(1:colon_pos-1))))
        case ("R")  ; VarType = TYPE_REAL
        case ("I")  ; VarType = TYPE_INTEGER
        case ("L")  ; VarType = TYPE_LOGICAL
        case ("S")  ; VarType = TYPE_STRING
        case ("RA") ; VarType = TYPE_REAL_ARRAY
        case ("IA") ; VarType = TYPE_INT_ARRAY
        case default; cycle  ! Ignore non-conforming line
    end select

    ! Extract name
    VarName = adjustl(trim(chaine(colon_pos+1:eq_pos-1)))

    ! Extract raw value
    VarValue = adjustl(trim(chaine(eq_pos+1:)))

    ! Convert value
    select case (VarType)
        case (TYPE_REAL)
            read(VarValue,*,IOSTAT=ios) RValue
            if (ios == 0) then
                call AddUserVar(User_Parameters, VarName, VarType, RValue=RValue)
            end if
            
        case (TYPE_INTEGER)
            read(VarValue,*,IOSTAT=ios) IValue
            if (ios == 0) then
                call AddUserVar(User_Parameters, VarName, VarType, IValue=IValue)
            end if

        case (TYPE_LOGICAL)
            read(VarValue,*,IOSTAT=ios) LValue
            if (ios == 0) then
                call AddUserVar(User_Parameters, VarName, VarType, LValue=LValue)
            end if

        case (TYPE_STRING)
            print *, VarValue
            read(VarValue,'(A)',IOSTAT=ios) SValue
            if (ios == 0) THEN
                ! Remove the quotation marks around the string
                SValue = TRIM(ADJUSTL(VarValue(1:LEN(VarValue)-1)))
               call AddUserVar(User_Parameters, VarName, VarType, SValue=SValue)
            end if

        case (TYPE_REAL_ARRAY)
            n = 1
            do i = 1, len_trim(VarValue)
                if (VarValue(i:i) == ',') n = n + 1
            end do
            allocate(RArray(n))
            read(VarValue, *, IOSTAT=ios) RArray
            if (ios == 0) then
                call AddUserVar(User_Parameters, VarName, VarType, RArray=RArray)
            end if
            deallocate(RArray)

        case (TYPE_INT_ARRAY)
            n = 1
            do i = 1, len_trim(VarValue)
                if (VarValue(i:i) == ',') n = n + 1
            end do
            allocate(IArray(n))
            read(VarValue, *, IOSTAT=ios) IArray
            if (ios == 0) then
                call AddUserVar(User_Parameters, VarName, VarType, IArray=IArray)
            end if
            deallocate(IArray)
        case default
            cycle  ! Ignore non-conforming line
    end select

END DO

close(ul)
end subroutine LEC_USER
