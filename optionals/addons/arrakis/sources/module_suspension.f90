! *****************************************************************************
module module_suspension
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Bedload module
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: dp, nx, eps
implicit none
! -----------------------------------------------------------------------------



contains



! *****************************************************************************
! *****************************************************************************
!                   NON-COHESIVE SUSPENSION SOURCE TERM
! *****************************************************************************
! *****************************************************************************



! *****************************************************************************
subroutine compute_suspension_ceq(h, u, t)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Compute suspended sediment equilirbium concentration
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: rho, g, Lx, fric, rhos, eps_num, Ceq_susp, Czr_susp, &
                       suspension_formula, tau_adim, difu, susp_critdiff, &
                       nu_u, susp_nu_u, susp_taus_scheme, bed_fric_coef, &
                       ws_susp, ntrac
use module_bedload, only: qs, damping_coef
use module_friction, only: tau
implicit none
real(kind=dp), intent(in) :: h  (0:nx+1)
real(kind=dp), intent(in) :: u  (0:nx+1)
real(kind=dp), intent(in) :: t  (0:nx+1,ntrac)
real(kind=dp)             :: qsed, taus, tau0, taup, taum, fr
real(kind=dp)             :: ustar, Ro, B, csratio, aux
real(kind=dp)             :: zref = 0d0
integer                   :: i
logical                   :: rouse_profile = .False.
! -----------------------------------------------------------------------------
!$OMP parallel do  &
!$OMP private(qsed, taus, fr, tau0, taup, taum) &
!$OMP shared(suspension_formula, Ceq_susp, h, u, Lx, fric, tau_adim, &
!$OMP        rhos, difu, nu_u, susp_nu_u, susp_critdiff, &
!$OMP        susp_taus_scheme)
do i=1,nx
  ! ********************
  ! compute shear stress
  ! ********************
  if (suspension_formula.gt.1) then
    ! centered scheme
    if (susp_taus_scheme.eq.0) then
      taus = tau(h(i), u(i), Lx(i), 0d0, fric(i)*bed_fric_coef)*tau_adim
    ! upwind scheme
    else if (susp_taus_scheme.eq.1) then
      taup = tau(h(i+1), u(i+1), Lx(i+1), 0d0, fric(i+1)*bed_fric_coef)
      tau0 = tau(h(i)  , u(i)  , Lx(i)  , 0d0, fric(i)*bed_fric_coef)
      taum = tau(h(i-1), u(i-1), Lx(i-1), 0d0, fric(i-1)*bed_fric_coef)
      fr = u(i)/max(sqrt(g*h(i)), eps_num)
      if (fr.ge.1) then
        taus = 0.5d0*(tau0 + taup)*tau_adim
      else
        taus = 0.5d0*(taum + tau0)*tau_adim
      endif
    else
      write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
      write(*,*) ' Unknown SCHEME FOR SHEAR STRESS            '
      write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
      stop
    endif
  endif
  ! ****************************************
  ! additional diffusivity for critical flow
  ! ****************************************
  if (susp_critdiff.eqv..True.) then
    fr = u(i)/max(sqrt(g*h(i)), eps_num)
    difu(i) = nu_u + susp_nu_u*fr**2d0
  endif
  ! ***********
  ! compute Ceq
  ! ***********
  ! compute Ceq from qs, with qs from bedload module
  ! ------------------------------------------------
  if (suspension_formula.eq.1) then
    qsed = qs(h(i), u(i), Lx(i), 0d0, fric(i)*bed_fric_coef)
    Ceq_susp(i) = rhos*qsed/max(h(i)*u(i), eps_num)
    rouse_profile = .False.
  ! Engelund and Hansen (1967)
  ! --------------------------
  else if (suspension_formula.eq.2) then
    call compute_ceq_eh(h(i), u(i), Lx(i), fric(i)*bed_fric_coef, &
                        taus, Ceq_susp(i))
    rouse_profile = .False. ! False in Courlis
  ! Van Rijn (1984)
  ! ---------------
  else if (suspension_formula.eq.3) then
    call compute_ceq_vr(fric(i), taus, Ceq_susp(i), zref)
    rouse_profile = .True. ! True in Gaia
  ! Zyserman and Fredsoe (1994)
  ! ---------------------------
  else if (suspension_formula.eq.4) then
    call compute_ceq_zf(taus, Ceq_susp(i), zref)
    rouse_profile = .True. ! True in Gaia
  else
    write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
    write(*,*) ' Unknown SUSPENSION FORMULA                 '
    write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
    stop
  endif
  ! ***************
  ! compute C(zref)
  ! ***************
  if (rouse_profile.eqv..True.) then
    ! Rouse number
    ustar = sqrt(tau(h(i), u(i), Lx(i), 0d0, fric(i))/rho)
    Ro = min(ws_susp/(0.4d0*ustar), 4d0)
    ! Rouse profile -> csratio
    B = zref/max(h(i), zref)
    aux = Ro-1.d0
    if(abs(aux).gt.1.d-4) then
      aux = min(aux, 3.d0)
      csratio = B*(1.d0-B**aux)/aux
    else
      csratio = -B*log(B)
    endif
    csratio = max(1.d0/max(csratio, eps_num),1.d0)
  else
    csratio = 1d0
  endif
  ! C(zref) = C/profile
  Czr_susp(i) = t(i,1)*csratio
enddo
!$OMP end parallel do
! -----------------------------------------------------------------------------
end subroutine
! *****************************************************************************



! *****************************************************************************
subroutine source_suspension(zb, zf, h, Ceq, Czr, ht, EmD)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Compute suspended sediment erosion-deposition source term;
! time schemes for Tracer: explicit or implicit
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: eps_num, dt, susp_trac_scheme, suspension_coef, ws_susp,&
                       eps_b_damping, eps_b
use module_bedload, only: qs, damping_coef
real(kind=dp), intent(in)    :: zf, zb, h, Ceq, Czr
real(kind=dp), intent(inout) :: ht, EmD
real(kind=dp)                :: aux, b, rb
! -----------------------------------------------------------------------------
! Erosion-Deposition source term
EmD = suspension_coef*ws_susp*(Ceq-Czr)

! Non-erodible bed layer damping zone
if (eps_b_damping.eq.1) then
  b = max(zb-zf, 0d0)
  if (b.le.eps_b) then
    rb = b/eps_b
    if (EmD.gt.0d0) then !if erosion
      EmD = EmD*damping_coef(rb)
    endif
  endif
endif

! Update tracer
if (susp_trac_scheme.eq.0) then
  ! Explicit time scheme with limiter
  EmD = max(EmD, -ht/dt)
  ht = ht + dt*EmD
else
  ! Implicit time scheme
  aux = dt*suspension_coef*ws_susp
  ht = (ht + aux*Ceq)/(1d0 + aux/max(h, eps))
endif
! -----------------------------------------------------------------------------
end subroutine
! *****************************************************************************



! *****************************************************************************
! *****************************************************************************
!                          SUSPENSION FUNCTIONS
! *****************************************************************************
! *****************************************************************************



! *****************************************************************************
function settling_velocity(d50)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Compute suspended sediments settling velocity
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: g, rho, rhos, nu_w
implicit none
real(kind=dp), intent(in) :: d50
real(kind=dp)             :: settling_velocity
real(kind=dp)             :: s
! -----------------------------------------------------------------------------
s = rhos/rho
! Low Reynolds : Stokes' law
! ~~~~~~~~~~~~~~~~~~~~~~~~~~
if (d50 .lt. 1d-4) then
  settling_velocity = abs(s-1d0)*(g*d50**2d0)/(18d0*nu_w)
! High Reynolds :  Van Rijn (1985)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
elseif (d50 .gt. 1d-3) then
  settling_velocity =  1.1d0*sqrt((s-1d0)*g*d50)
! Intermediate : Ruby and Zanke (1977)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
else 
  settling_velocity = (1d1*nu_w/d50)*(sqrt(1d0+ abs(s-1d0) &
                                    *g*d50**3d0/(1d2*nu_w**2d0))-1d0)
endif
! -----------------------------------------------------------------------------
end function
! *****************************************************************************



! *****************************************************************************
subroutine compute_ceq_eh(h, u, Lx, fc, taus, ceq_eh)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Engelund and Hansen (1967)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: rhos, rho, d50, g, eps, eps_num
use module_friction, only: hydraulic_radius, tau
implicit none
real(kind=dp), intent(in)    :: h, u, Lx, fc, taus
real(kind=dp), intent(inout) :: ceq_eh
real(kind=dp)                :: qs_eh, Rh, R, coef
! -----------------------------------------------------------------------------
R = (rhos-rho)/rho
coef = dsqrt(R*g*d50**3d0)
Rh = hydraulic_radius(h, Lx)
! solid flux
qs_eh = (0.05d0*coef*(fc**2)*(Rh**(1d0/3d0))/g)*(taus**(5d0/2d0))
! equilibium concentration
ceq_eh = rhos*qs_eh/max(h*u, eps_num)
! -----------------------------------------------------------------------------
end subroutine
! *****************************************************************************



! *****************************************************************************
subroutine compute_ceq_vr(fc, taus, ceq_vr, zref)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! van Rijn L.C. Sediment transport - Part II : suspended load. 
! J. of Hydraulic Division, HY11:1631–1641, 1984.
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: rhos, rho, d50, g, nu_w, eps, tau_c, eps_num
implicit none
real(kind=dp), intent(in)    :: fc, taus
real(kind=dp), intent(inout) :: ceq_vr, zref
real(kind=dp)                :: R, Ds, ks, aux
! -----------------------------------------------------------------------------
if (abs(taus).gt.tau_c) then
  R = (rhos-rho)/rho
  Ds = d50*(R*g/(nu_w**2d0))**(1d0/3d0)
  ks = (8.3d0*dsqrt(g)/fc)**6d0
  zref = 0.5d0*ks
  aux = (taus-tau_c)/tau_c
  ceq_vr = 0.015*d50*sqrt(aux**3d0)/(zref*Ds**0.3d0)
else
  ceq_vr = 0.d0
endif
! convert to kg.m-3
ceq_vr = min(ceq_vr, 0.6d0)*rhos
! -----------------------------------------------------------------------------
end subroutine
! *****************************************************************************



! *****************************************************************************
subroutine compute_ceq_zf(taus, ceq_zf, zref)
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
! Zyserman J.A. and Fredsoe J. 
! Data analysis of bed concentration of suspended sediment.
! Journal of Hydraulic Engineering, 120:1021–1042, 1994.
! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
use module_data, only: rhos, rho, g, nu_w, eps, tau_c, eps_num, d50
implicit none
real(kind=dp), intent(in)    :: taus
real(kind=dp), intent(inout) :: ceq_zf, zref
real(kind=dp)                :: aux
! -----------------------------------------------------------------------------
if (abs(taus).gt.tau_c) then
  aux = (taus-tau_c)**1.75d0
  ceq_zf = 0.331d0*aux/(1d0 + 0.72d0*aux)
else
  ceq_zf = 0.d0
endif
! convert to kg.m-3
ceq_zf = min(ceq_zf, 0.6d0)*rhos
zref = 3d0*d50
! -----------------------------------------------------------------------------
end subroutine
! *****************************************************************************



end module
! *****************************************************************************