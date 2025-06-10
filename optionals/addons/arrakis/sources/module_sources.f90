! *****************************************************************************
module module_sources
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Sources module (friction)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: dp, nx, g
implicit none
! -----------------------------------------------------------------------------



contains



! *****************************************************************************
subroutine source_friction(h, Rh, q, fc)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! time splitting scheme (i.e. friction solved after advection)
! time schemes for friction: explicit / semi-implicit / implicit
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: frict_law, frict_scheme, dt, eps, eps_num
implicit none
real(kind=dp), intent(in)    :: h
real(kind=dp), intent(in)    :: Rh
real(kind=dp), intent(in)    :: fc
real(kind=dp), intent(inout) :: q
real(kind=dp)                :: af
! -----------------------------------------------------------------------------
! no friction if dry cell or near zero hydraulic radius
if (q.ne.0 .and. h.ge.eps .and. Rh.ge.eps_num) then
  ! ---------------------------------------------------------------------------
  if(frict_law.eq.0) then
    af = 0.d0
  ! Fanning :
  elseif(frict_law.eq.1) then
    af = dt*fc/(h*abs(q))
  ! Chezy :
  elseif (frict_law.eq.2) then
    af = dt*g/((fc**2.d0)*h*Rh)
  ! Strickler :
  elseif (frict_law.eq.3) then
    af = dt*g/((fc**2.d0)*h*(Rh**(4.d0/3.d0)))
  else
    write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++'
    write(*,*) ' Unknown BOTTOM FRICTION LAW '
    write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++'
    stop
  endif
  ! ---------------------------------------------------------------------------
  if ((frict_law.ne.0).and.(fc.gt.0)) then
    ! Explicit :
    if(frict_scheme.eq.1) then
      q = q*(1 - af*abs(q))
    ! Semi-implicit :
    elseif(frict_scheme.eq.2) then
      q = q/(1.d0 + af*abs(q))
    ! Implicit :
    elseif(frict_scheme.eq.3) then
      if(q.gt.0) then
        q = (-1.d0 + dsqrt(1.d0 + 4.d0*af*q))/(2.d0*af)
      else
        q = ( 1.d0 - dsqrt(1.d0 - 4.d0*af*q))/(2.d0*af)
      endif
    else
      write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++'
      write(*,*) ' Unknown BOTTOM FRICTION SCHEME '
      write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++'
      stop
    endif
  endif 
endif ! q!=0, h>0, Rh>0
! -----------------------------------------------------------------------------
end subroutine
! *****************************************************************************



end module
! *****************************************************************************