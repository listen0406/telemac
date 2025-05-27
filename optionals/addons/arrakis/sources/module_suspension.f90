


      ! ****************************************************************
      module module_suspension
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Bedload module
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: dp, nx, eps
      implicit none
      ! ----------------------------------------------------------------




      contains




      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      !              NON-COHESIVE SUSPENSION SOURCE TERM
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************




      !*****************************************************************
      subroutine compute_suspension_ceq(h, u)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Compute suspended sediment equilirbium concentration
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: g, Lx, fric, porosite, rhos, eps_num, &
     &                       Ceq_susp, suspension_formula, tau_adim
      use module_bedload, only: qs, damping_coef, tau
      implicit none
      real(kind=dp), intent(in)        :: h  (0:nx+1)
      real(kind=dp), intent(in)        :: u  (0:nx+1)
      real(kind=dp)                    :: qsed, taus
      real(kind=dp)                    :: tau0, taup, taum, fr
      integer                          :: i
      integer, parameter               :: tau_scheme = 1
      ! ----------------------------------------------------------------
      !$OMP parallel do default(none) &
      !$OMP private(qsed, taus, fr, tau0, taup, taum) &
      !$OMP shared(suspension_formula, Ceq_susp, h, u, Lx, fric, &
      !$OMP        tau_adim, porosite, rhos)
      do i=1,nx
        ! ********************
        ! compute shear stress
        ! ********************
        if (suspension_formula.gt.1) then
          ! centered scheme
          if (tau_scheme.eq.0) then
            taus = tau(h(i), u(i), Lx(i), 0d0, fric(i))*tau_adim
          ! upwind scheme
          else if (tau_scheme.eq.1) then
            taup = tau(h(i+1), u(i+1), Lx(i+1), 0d0, fric(i+1))
            tau0 = tau(h(i)  , u(i)  , Lx(i)  , 0d0, fric(i))
            taum = tau(h(i-1), u(i-1), Lx(i-1), 0d0, fric(i-1))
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
        ! ************************************************
        ! compute Ceq from qs, with qs from bedload module
        ! ************************************************
        if (suspension_formula.eq.1) then
          qsed = qs(h(i), u(i), Lx(i), 0d0, fric(i))
          Ceq_susp(i) = (1d0-porosite)*rhos*qsed/max(h(i)*u(i), eps_num)
        ! **************************
        ! Engelund and Hansen (1967)
        ! **************************
        else if (suspension_formula.eq.2) then
          Ceq_susp(i) = ceq_eh(h(i), u(i), Lx(i), fric(i), taus)
        ! ***************
        ! Van Rijn (1984)
        ! ***************
        else if (suspension_formula.eq.3) then
          Ceq_susp(i) = ceq_vr(fric(i), taus)
        ! ***************************
        ! Zyserman and Fredsoe (1994)
        ! ***************************
        else if (suspension_formula.eq.4) then
          Ceq_susp(i) = ceq_zf(taus)
        else
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
          write(*,*) ' Unknown SUSPENSION FORMULA                 '
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
          stop
        endif
      enddo
      !$OMP end parallel do
      ! ----------------------------------------------------------------
      end subroutine
      !*****************************************************************




      !*****************************************************************
      subroutine source_suspension(zb, zf, h, Ceq, ht, EmD)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Compute suspended sediment erosion-deposition source term;
      ! time schemes for Tracer: explicit or implicit
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: eps_num, dt, susp_trac_scheme, &
    &                        suspension_coef, ws_susp, &
    &                        eps_b_damping, eps_b
      use module_bedload, only: qs, damping_coef
      real(kind=dp), intent(in)        :: zf, zb, h, Ceq
      real(kind=dp), intent(inout)     :: ht, EmD
      real(kind=dp)                    :: C, aux
      real(kind=dp)                    :: b, rb
      ! ----------------------------------------------------------------
      ! Suspended concentration value
      C = ht/max(h, eps)

      ! Erosion-Deposition source term
      EmD = suspension_coef*ws_susp*(Ceq-C)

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
      ! ----------------------------------------------------------------
      end subroutine
      !*****************************************************************




      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      !                       SUSPENSION FUNCTIONS
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************




      ! ****************************************************************
      function settling_velocity(d50)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Compute suspended sediments settling velocity
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: g, rho, rhos, nu_w
      implicit none
      real(kind=dp), intent(in)        :: d50
      real(kind=dp)                    :: settling_velocity
      real(kind=dp)                    :: s
      ! ----------------------------------------------------------------
      s = rhos/rho
      ! ----------------------------------------------------------------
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
     &                    *g*d50**3d0/(1d2*nu_w**2d0)) - 1d0)
      endif
      ! ----------------------------------------------------------------
      return
      end function
      ! ****************************************************************




      !*****************************************************************
      function ceq_eh(h, u, Lx, fc, taus)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Engelund and Hansen (1967)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~   
      use module_data, only: porosite, rhos, rho, d50, g, &
     &                       eps, eps_num
      use module_bedload, only: hydraulic_radius, tau
      implicit none
      ! ----------------------------------------------------------------
      real(kind=dp), intent(in)        :: h, u, Lx, fc, taus
      real(kind=dp)                    :: qs_eh, Rh, R, coef
      real(kind=dp)                    :: ceq_eh
      ! ----------------------------------------------------------------
      R = (rhos-rho)/rho
      coef = dsqrt(R*g*d50**3d0)
      Rh = hydraulic_radius(h, Lx)
      ! solid flux
      qs_eh = (0.05d0*coef*(fc**2)*(Rh**(1d0/3d0))/g)*(taus**(5d0/2d0))
      ! equilibium concentration
      ceq_eh = (1d0-porosite)*rhos*qs_eh/max(h*u, eps_num)
      ! ----------------------------------------------------------------
      return
      end function
      !*****************************************************************




      !*****************************************************************
      function ceq_vr(fc, taus)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! van Rijn L.C. Sediment transport - Part II : suspended load. 
      ! J. of Hydraulic Division, HY11:1631–1641, 1984.
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~   
      use module_data, only: rhos, rho, d50, g, nu_w, eps, tau_c, &
     &                       eps_num
      implicit none
      ! ----------------------------------------------------------------
      real(kind=dp), intent(in)        :: fc, taus
      real(kind=dp)                    :: R, Ds, zref, ks
      real(kind=dp)                    :: ceq_vr
      ! ----------------------------------------------------------------
      if (abs(taus).gt.tau_c) then
        R = (rhos-rho)/rho
        Ds = d50*(R*g/nu_w**2d0)**(1d0/3d0)
        ks = (8.3d0*dsqrt(g)/fc)**6d0
        zref = 0.5d0*ks
        ceq_vr = 0.015d0*d50*(((taus/tau_c)-1d0)**1.5d0)/(zref*Ds**0.3d0)
      else
        ceq_vr = 0.d0
      endif
      ! ----------------------------------------------------------------
      return
      end function
      !*****************************************************************




      !*****************************************************************
      function ceq_zf(taus)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Zyserman J.A. and Fredsoe J. 
      ! Data analysis of bed concentration of suspended sediment.
      ! Journal of Hydraulic Engineering, 120:1021–1042, 1994.
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~   
      use module_data, only: rho, g, nu_w, eps, tau_c, eps_num
      implicit none
      ! ----------------------------------------------------------------
      real(kind=dp), intent(in)        :: taus
      real(kind=dp)                    :: aux
      real(kind=dp)                    :: ceq_zf
      ! ----------------------------------------------------------------
      if (abs(taus).gt.tau_c) then
        aux = (taus-tau_c)**1.75d0
        ceq_zf = 0.331d0*aux/(1d0 + 0.72d0*aux)
      else
        ceq_zf = 0.d0
      endif
      ! ----------------------------------------------------------------
      return
      end function
      !*****************************************************************




      end module
      ! ****************************************************************
