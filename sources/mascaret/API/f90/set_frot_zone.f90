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

! *********************************************************************
! PROGICIEL : MASCARET       J.-M. LACOMBE
!
! VERSION : V8P2R0              EDF-CEREMA
! *********************************************************************
   !.................................................................................................................................
   ! Impose une valeur constante ou rajoute un increment au Ks d'une zone
   ! .................................................................................................................................
subroutine  SET_FROT_ZONE(Erreur, Identifiant, Zone, MinMaj, Mult, Const)
   use M_APIMASCARET_STATIC
   use M_MODELE_MASCARET_T   ! Type MODELE_MASCARET_T
   use M_CONSTANTES_CALCUL_C

   implicit none

   integer, intent(out) :: Erreur         ! different de 0 si erreur
   integer              :: Identifiant    ! Identifiant de l'instance Mascaret retourne par "CREATE_MASCARET"
   integer, intent(in)  :: Zone           ! Index identifiant la Zone
   integer, intent(in)  :: MinMaj         ! Selecteur lit min (1) lit maj (2)
   real(8), intent(out) :: Mult           ! Coefficient multiplicatif de Ks = Mult * Ks + Const
   real(8), intent(out) :: Const          ! Coefficient additif de Ks = Mult * Ks + Const

   !-- Scalaires locaux
   type(MODELE_MASCARET_T)  :: Model
   type(ETAT_MASCARET_T)    :: Etat
   integer :: ideb, ifin

   Erreur = TEST_INIT_AND_ID(Identifiant, 'GET_LIGNE')
   if (Erreur > 0 ) then
      RETURN
   end if
   Model = ptrTabMascaret(Identifiant)%ModeleMascaret

   ideb = Model%ZonesFrottement(Zone)%SectionDeb
   ifin = Model%ZonesFrottement(Zone)%SectionFin

   select case(MinMaj)
   case(1)
      if (.not. associated(Model%CF1)) return
      if ( Mult /= 0. ) then
         Model%CF1(ideb:ifin) = Mult * Model%CF1(ideb:ifin) + Const
      else
         Model%CF1(ideb:ifin) = Const
      end if
   case(2)
      if (.not. associated(Model%CF2)) return
      if ( Mult /= 0. ) then
         Model%CF2(ideb:ifin) = Mult * Model%CF2(ideb:ifin) + Const
      else
         Model%CF2(ideb:ifin) = Const
      end if
   end select

   return

end subroutine SET_FROT_ZONE
