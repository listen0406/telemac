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

subroutine LEC_COMMASTRING_REAL_ARRAY(Value,String)

    implicit none
    integer :: pos_comma, count, i, start
    character(len=256) :: String, substring
    real, allocatable :: Value(:)

    
    count = 1  ! At least one value exists
    do while (index(String, ',') > 0)
        String = String(index(String, ',')+1:)
        count = count + 1
    end do
    allocate(Value(count))

    ! split
    start = 1
    do i = 1, count
        pos_comma = index(String(start:), ',')  ! position of comma
    if (pos_comma == 0) then
        substring = String(start:)  ! last element
    else
        substring = String(start:start + pos_comma - 2)  ! extract content before comma
    end if
    read(substring, *) Value(i)  ! convert the content to real
    if (pos_comma == 0) exit
    start = start + pos_comma  ! update the start position
    end do
    
end subroutine LEC_COMMASTRING_REAL_ARRAY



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
use M_MESSAGE_C           ! Definition des messages d'erreur
use M_CONSTANTES_CALCUL_C ! Constantes LIMNIGRAMME, HYDROGRAMME, etc.
use M_TRAITER_ERREUR_I    ! Inteface generique de gestion des erreurs
use M_LIRE_CHAINE_S       ! Lecture des lignes commentaires

use M_USER_T              ! Definition du type USER_T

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
integer     , parameter :: LEN_CHAINE = 80

!.. Variables locales ..
integer               :: ul           ! Unite logique du fichier
integer               :: retour       ! Code de retour de la fonction read
character(LEN_CHAINE) :: chaine       ! Chaine contenant une ligne du fichier
character(len=256)    :: value_string
character(len=30)     :: varname, type_var

integer                    :: nb_var, pos_colon, pos_equal, itt
real(DOUBLE), allocatable  :: RArray(:)   ! array of real number

!============================ Commentaires ============================
! Description du fichier lu :
!----------------------------
! Toute ligne de commentaire commence par le caractere "#"
!
!
!    Exemple :
!
!   R :Qout    =  0.
!   R :ZT      =  57.0
!   R :ZREG    =  57.0
!   RA:ZDISC   =  57.0,57.13,57.55,57.76
!    ...
!============================ Instructions ==============================

Erreur%Numero      = 0
retour = 0
!arbredappel_old    = trim(!Erreur%arbredappel)
!Erreur%arbredappel = trim(!Erreur%arbredappel)//'=>LEC_HYDRAU'

! ===============================================================
! Premiere lecture du fichier afin de connaitre le nombre de lois
! ===============================================================
! et de deceler les erreurs
! ===============================================================
! Ouverture du fichier a lire
! ---------------------------
! open(unit=fichier%Unite, file=fichier%Nom, access='SEQUENTIAL', &
! action='READ'      , form='FORMATTED' , iostat=RETOUR    , &
! position='rewind'  , status='OLD'     )
! if( RETOUR /= 0 ) then
! Erreur%Numero = 3
! Erreur%ft   = err_3
! Erreur%ft_c = err_3c
! call TRAITER_ERREUR  (Erreur, fichier%Nom)
! return
! end if

! ul = fichier%Unite

! ! ===============================================================
! ! 1 ere lecture du fichier pour dimensionner la taille des lois
! ! ===============================================================

! call LIRE_CHAINE_S( chaine , Fichier , CHAINE_COMMENTAIRE , retour )
! if( RETOUR /= 0 ) then
! Erreur%Numero = 380
! Erreur%ft     = err_380
! Erreur%ft_c   = err_380c
! call TRAITER_ERREUR( Erreur , Fichier%Nom )
! return
! endif

! ! number of varible
! nb_var = 0
! label_dimension_lois : do while( RETOUR == 0 )
! nb_var = nb_var + 1
! call LIRE_CHAINE_S( chaine , Fichier , CHAINE_COMMENTAIRE , retour )
! end do label_dimension_lois


! do itt = 0, nb_var
!     ! re-read the file and get the type, name and value/values
!     read(ul, '(A)', iostat=RETOUR) chaine
!     if (RETOUR /= 0) exit

!     pos_colon = index(chaine, ':')
!     pos_equal = index(chaine, '=')

!     if (pos_colon == 0 .or. pos_equal == 0) cycle  ! Ignore invalid lines

!     ! Extract type
!     type_var = trim(adjustl(chaine(1:pos_colon-1)))

!     ! Extract variable name
!     varname = trim(adjustl(chaine(pos_colon+1:pos_equal-1)))

!     ! Extract values and count them
!     value_string = adjustl(chaine(pos_equal+1:))
!     call LEC_COMMASTRING_REAL_ARRAY( RArray, value_string )


!     if(type_var == 'RA') then
!         ! Subroutine to get the string to array

!         call AddUserVar(User_Parameters, &
!                         name, 5, RArray = RArray)

!     elseif(type_var == "R") then
       
!         call AddUserVar(User_Parameters, &
!                         name, 1, RValue =  RArray(0))

!     endif
! end do



! close(ul)

! !Erreur%arbredappel = !arbredappel_old

end subroutine LEC_USER
