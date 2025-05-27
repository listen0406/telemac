


      ! ****************************************************************
      module module_bc
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Boundary Conditions 
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: dp, nx, g
      implicit none
      ! ----------------------------------------------------------------



      contains




      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      !                    BOUNDARY CONDITIONS  
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************
      ! ****************************************************************




      ! ****************************************************************
      subroutine time_interp_bc(time, time_arr, val_arr, val)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! boundary conditions
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: 
      implicit none
      real(kind=dp), intent(in)              :: time
      real(kind=dp), intent(in)              :: time_arr(:)
      real(kind=dp), intent(in)              :: val_arr(:)
      real(kind=dp), intent(out)             :: val
      real(kind=dp)                          :: alpha
      integer                                :: i, ni
      logical                                :: found_value
      ! ----------------------------------------------------------------
      ni = size(val_arr)
      val = 0.d0
      found_value = .False.
      do i = 1, ni-1
        if ((time_arr(i) <= time).and.(time < time_arr(i+1))) then
          alpha = (time_arr(i+1)-time)/(time_arr(i+1)-time_arr(i))
          val = alpha*val_arr(i) + (1.d0-alpha)*val_arr(i+1)
          found_value = .True.
        end if
      end do
      ! ----------------------------------------------------------------
      if (found_value.eqv..False.) then
        write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
        write(*,*) ' ERROR READING LIQ BOUNDARY FILE, CHECK TIME'
        write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
        stop
      end if
      ! ----------------------------------------------------------------
      return
      end subroutine
      ! ****************************************************************




      ! ****************************************************************
      subroutine compute_cdl
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! boundary conditions
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: ntrac, time, &
    &                        bctype_l, bctypet_l, zsa, ha, ua, qa, ta, &
    &                        bctype_r, bctypet_r, zsb, hb, ub, qb, tb, &
    &                        clhorz, clqoru, &
    &                        use_bcfile_l, use_bcfile_r, &
    &                        time_bcl, time_bcr, field_bcl, field_bcr, &
    &                        bctypeqs_l, bctypeqs_r, &
    &                        vars_bcl, vars_bcr, &
    &                        nvars_bcl, nvars_bcr, &
    &                        qsa, qsb, Jeqa, Jeqb
      use module_io, only: integer_to_string
      implicit none
      real(kind=dp)    :: val_a, val_b
      integer          :: k, l
      character(len=4) :: char_trac
      ! ----------------------------------------------------------------
      ! LEFT BOUNDARY CONDITION
      ! ----------------------------------------------------------------
      ! ghost cell data from liq boundary file (time interpolation)
      ! **************************************
      if (use_bcfile_l.eqv..True.) then
        ! loop on fields in bc file
        do k=2,nvars_bcl ! skip time
          ! time interpolation
          call time_interp_bc(time, time_bcl, field_bcl(:,k-1), val_a)
          ! replace ghost cell imposed value with interpolated one
          if (vars_bcl(k).eq.'H') then
            ha = val_a
            clhorz = 1
          endif
          if (vars_bcl(k).eq.'ZS') then
            zsa = val_a
            clhorz = 0
          endif
          if (vars_bcl(k).eq.'Q') then
            qa = val_a
            clqoru = 1
          endif
          if (vars_bcl(k).eq.'U') then
            ua = val_a
            clqoru = 0
          endif
          ! tracers (tracer index up to 99 here)
          if (ntrac.gt.0) then
            do l=1,ntrac
              char_trac = integer_to_string(l)
              if ((vars_bcl(k).eq."T"//char_trac(4:4)).or. &
             &    (vars_bcl(k).eq."T"//char_trac(3:4))) then
                ta(l) = val_a
              endif
            enddo
          endif ! end if trac
        enddo ! end of field loop
        ! check values
        if (ha.lt.0d0) then
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
          write(*,*) ' ERROR IN LIQ BOUNDARY FILE,                '
          write(*,*) ' IMPOSED WATER DEPTH H < 0                  '
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
          stop
        endif
      end if
      ! compute fluxes of left boundary
      ! *******************************
      call flux_cdl_ghostcell( 1, bctype_l, bctypet_l, bctypeqs_l, &
     &                        zsa, ha, ua, qa, ta, qsa, Jeqa)
      ! ----------------------------------------------------------------
      ! RIGHT BOUNDARY CONDITION
      ! ----------------------------------------------------------------
      ! ghost cell data from liq boundary file (time interpolation)
      ! *******************************
      if (use_bcfile_r.eqv..True.) then
        ! loop on fields in bc file
        do k=2,nvars_bcr ! skip time
          ! time interpolation
          call time_interp_bc(time, time_bcr, field_bcr(:,k-1), val_b)
          ! replace ghost cell imposed value with interpolated one
          if (vars_bcr(k).eq.'H') then
            hb = val_b
            clhorz = 1
          endif
          if (vars_bcr(k).eq.'ZS') then
            zsb = val_b
            clhorz = 0
          endif
          if (vars_bcr(k).eq.'Q') then
            qb =-val_b
            clqoru = 1
          endif
          if (vars_bcr(k).eq.'U') then
            ub =-val_b
            clqoru = 0
          endif
          ! tracers (tracer index up to 99 here)
          if (ntrac.gt.0) then
            do l=1,ntrac
              char_trac = integer_to_string(l)
              if ((vars_bcr(k).eq."T"//char_trac(4:4)).or. &
             &    (vars_bcr(k).eq."T"//char_trac(3:4))) then
                tb(l) = val_b
              endif
            enddo
          endif ! end if trac
        enddo ! end of field loop
        ! check values
        if (hb.lt.0d0) then
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
          write(*,*) ' ERROR IN LIQ BOUNDARY FILE,                '
          write(*,*) ' IMPOSED WATER DEPTH H < 0                  '
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
          stop
        endif
      end if
      ! compute fluxes of right boundary
      ! ********************************
      call flux_cdl_ghostcell(nx, bctype_r, bctypet_r, bctypeqs_r, &
     &                        zsb, hb, ub, qb, tb, qsb, Jeqb)
      ! ----------------------------------------------------------------
      return
      end subroutine
      ! ****************************************************************




      ! ****************************************************************
      subroutine flux_cdl_ghostcell(i, typcl, typclt, typclqs, &
     &                              zsu, hu, uu, qu, tu, qsu, Jeq)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! boundary conditions
      ! 
      ! Ghost cells:
      !  u : user imposed values
      !  i : internal
      !  e : external
      ! 
      !   Wu=ha,qa                             Wu=hb,qb <- user defined
      !    o---|---o---     ...      ---o---|---o
      !    0   A   1                   nx   B  nx+1
      !   We       Wi                  Wi       We
      ! 
      ! i==1 : left bnd flux computation
      ! i==nx: right bnd flux computation
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: eps, eps_num, h, u, t, ntrac, &
     &                       clhorz, clqoru, fric, &
     &                       flut_l, flut_r, & 
     &                       exner, bedload, qsed, bedload_formula, &
     &                       zb, dx, Lx, Rh, fric, &
     &                       bnd_extrapolation, bnd_flusrc, bnd_highord, &
     &                       ordre, corr_bp, corr_bm
      use module_bedload, only: qs
      implicit none
      integer, intent(in)          :: i
      integer, intent(in)          :: typcl, typclqs
      integer, intent(in)          :: typclt(:)
      real(kind=dp), intent(in)    :: zsu, hu, uu, qu, qsu, Jeq
      real(kind=dp), intent(in)    :: tu(:)
      real(kind=dp)                :: he, ue, qe, ce, te, ze
      real(kind=dp)                :: hi, ui, ci, zi, zip, zim
      real(kind=dp)                :: fh_bord, fq_bord, ft_bord
      real(kind=dp)                :: qsedi, qsede, ueq
      real(kind=dp)                :: fqsed_bord
      real(kind=dp)                :: lamb1, lamb2, regime, sgn, gradz
      real(kind=dp)                :: dz, hec, dz_rec
      integer                      :: k, j, shift
      integer                      :: bnd_highord_loc
      ! ----------------------------------------------------------------
      bnd_highord_loc = bnd_highord
      ! ----------------------------------------------------------------
      ! sign for left/right bnd
      if (i.eq.1) then
        sgn = -1d0
      else
        sgn = 1d0
      endif
      ! ----------------------------------------------------------------
      ! internal state
      hi = h(i)
      ui = u(i)
      zi = zb(i)
      zip = zb(i+1)
      zim = zb(i-1)
      
      ! ----------------------------------------------------------------
      ! bottom ghost cell:
      ! ----------------------------------------------------------------
      ! SVE
      ! ~~~
      if (exner.eqv..True.) then
        ! no extrapolation
        if (bnd_extrapolation.eq.0) then
          ze = zi
        ! recompute extrapolation because zb variable
        else
          ! dz of second order rec
          if (ordre.gt.1) then
            if (i.eq.1) then
              dz_rec = corr_bm(i+1)-corr_bp(i)
            else
              dz_rec = corr_bm(i)-corr_bp(i-1)
            endif
          else
            dz_rec = 0d0
          endif
          dz_rec = 0d0
          ! extrapolation of zb        
          if (i.eq.1) then
            gradz = (zip-zi+dz_rec)/dx(i)
            ze = zi-gradz*dx(i-1)
          else
            gradz = (zi-zim+dz_rec)/dx(i-1)
            ze = zi+gradz*dx(i)
          endif
        endif
      ! SV
      ! ~~
      else
        ! extrapolation computed in init_geometry
        if (i.eq.1) then
          ze = zim
        else
          ze = zip
        endif
      endif
      ! boundary zb step
      dz = zi-ze

      ! ----------------------------------------------------------------
      ! hydrodynamic boundary conditions
      ! ----------------------------------------------------------------
      ! ~~~~~~~~~~~~~
      ! wall boundary
      ! ~~~~~~~~~~~~~
      if (typcl == 1) then
        bnd_highord_loc = 0
        he = max(0d0, hi + dz) ! +dz to get constant free surface
        ue = -ui
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! h imposed (fluvial or torrential inflow)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      elseif (typcl == 2) then
        ! free surface imposed ~> compute water depth
        if (clhorz.eq.0) then
          he = zsu-ze
        else
          he = hu
        endif
        ! correction if extrapolation of zb
        if (bnd_extrapolation.eq.1) then
          hec = max(0d0, he-dz)
        else
          hec = he
        endif
        ! compute bc :
        ci = sqrt(g*hi)
        ce = sqrt(g*hec)
        lamb1 = ui - ci
        lamb2 = ui + ci
        regime = lamb1*lamb2
        if ((regime.lt.0d0).or.(ui.le.0d0)) then
          ! fluvial or torrential inflow
          if (hi>eps) then
            if (regime.lt.0d0) then
              ! fluvial: conservation of Riemann invariant 
              ue = ui + sgn*2.d0*(ci-ce)
            else
              ! torrential inflow: imposition of h and u
              if (clqoru.eq.1) then
                qe = qu
                ue = qe/max(eps, he)
              else
                ue = uu
              endif
            endif
          else
            ! dry cell
            ue = 0d0
          endif
        else
          ! torrential outflow: no need to impose h nor u
          he = 0d0
          ue = ui
        endif
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! u imposed (fluvial or torrential inflow)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      elseif (typcl == 3) then
        ! flowrate imposed ~> compute velocity
        if (clqoru.eq.1) then
          qe = qu
          ue = qe/max(eps, hi)
        ! velocity imposed
        else
          ue = uu
        endif
        ci = sqrt(g*hi)
        lamb1 = ui - ci
        lamb2 = ui + ci
        regime = lamb1*lamb2
        ! check that imposed velocity is not zero
        if (abs(ue).lt.eps_num) then
          bnd_highord_loc = 0
          ! Neuman
          he = hi + dz
          ue = ui
        else
          if ((regime.lt.0d0).or.(ui.le.0d0)) then
            ! fluvial or torrential inflow
            if (regime.lt.0d0) then
              ! fluvial: conservation of Riemann invariant
              he = ((ui - ue + sgn*2d0*sqrt(g*hi))**2)/(4d0*g) 
            else
              ! torrential inflow: imposition of h and u
              if (clhorz.eq.0) then
                he = zsu - ze
              else
                he = hu
              endif
            endif
          else
            ! torrential outflow: no need to impose h nor u
            he = 0d0
            ue = ui
          endif
        endif
      ! ~~~~~~~~~~~~~~~~~~~~~~~~
      ! torrential inlet -> h, u 
      ! ~~~~~~~~~~~~~~~~~~~~~~~~
      elseif (typcl == 4) then
        bnd_highord_loc = 0
        if (clhorz.eq.0) then
          he = zsu - ze
        else
          he = hu
        endif
        if (clqoru.eq.1) then
          ue = qu/max(eps, he)
        else
          ue = uu
        endif
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~
      ! torrential outlet -> none 
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~
      elseif (typcl == 5) then
        bnd_highord_loc = 0
        he = 0d0 ! hi
        ue = ui
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Neuman on h and u (strong imposition)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      elseif (typcl == 6) then
        bnd_highord_loc = 0
        he = max(0d0, hi + dz)
        ue = ui
      ! ~~~~~~~~
      ! Periodic
      ! ~~~~~~~~
      elseif (typcl == 7) then
        bnd_highord_loc = 0
        if (i.eq.1) then
          he = h(nx)
          ue = u(nx)
        elseif (i.eq.nx) then
          he = h(1)
          ue = u(1)
        endif
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      else
        write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
        write(*,*) ' Unknown LEFT or RIGHT BOUNDARY CONDITION   '
        write(*,*) '++++++++++++++++++++++++++++++++++++++++++++'
        stop
      endif

      ! ----------------------------------------------------------------
      ! bedload boundary conditions:
      ! ----------------------------------------------------------------
      if (bedload.eqv..True.) then
        ! bedload flux on last cell
        qsedi = qsed(i)
        ! ~~~~~~~~~~~~~~~~~~~~~
        ! Dirichlet, qs imposed
        ! ~~~~~~~~~~~~~~~~~~~~~
        if(typclqs.eq.1) then
          qsede = qsu
        ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        ! Dirichlet, equilibrium slope
        ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        else if(typclqs.eq.4) then
          ! shift cell for computation of qsede
          shift = 0
          if (i.eq.1) then
            j = i+shift
          elseif (i.eq.nx) then
            j = i-shift
          endif
          ! Grass formula -> Jeq replaced by equilibrium velocity
          if (bedload_formula.le.2) then
            ueq = sqrt(Jeq*fric(j)**2*Rh(j)**(4d0/3d0))
            qsede = qs(h(j), ueq, Lx(j), 0d0, fric(j))
          ! Other formulas (which depend on J)
          else
            qsede = qs(h(j), u(j), Lx(j), Jeq, fric(j))
          endif
        ! ~~~~~~
        ! Neuman
        ! ~~~~~~
        elseif(typclqs.eq.2) then
          qsede = qsed(i)
        ! ~~~~~~~~
        ! Periodic
        ! ~~~~~~~~
        elseif(typclqs.eq.3) then
          if (i.eq.1) then
            qsede = qsed(nx)
          elseif (i.eq.nx) then
            qsede = qsed(1)
          endif
        else
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++++'
          write(*,*) ' Unknown LEFT or RIGHT BEDLOAD BOUNDARY CONDITION   '
          write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++++'
          stop
        endif
      endif

      ! ----------------------------------------------------------------
      ! Flux computation
      ! ----------------------------------------------------------------
      ! Flux Shallow Water system
      ! *************************
      if (bedload.eqv..False.) then
        ! left bnd
        if (i.eq.1) then
          call flux_bc_sv(i, fh_bord, fq_bord, he, hi, ue, ui, &
     &                    ze, zi, bnd_flusrc, bnd_highord_loc)
        ! right bnd
        else
          call flux_bc_sv(i, fh_bord, fq_bord, hi, he, ui, ue, &
     &                    zi, ze, bnd_flusrc, bnd_highord_loc)
        endif

      ! Flux Shallow Water Exner system
      ! *******************************
      else 
        ! left bnd
        if (i.eq.1) then
          call flux_bc_sve(i, fh_bord, fq_bord, fqsed_bord, &
     &                     he, hi, ue, ui, ze, zi, qsede, qsedi, &
     &                     bnd_flusrc, bnd_highord_loc)
        ! right bnd
        else
          call flux_bc_sve(i, fh_bord, fq_bord, fqsed_bord, &
     &                     hi, he, ui, ue, zi, ze, qsedi, qsede, &
     &                     bnd_flusrc, bnd_highord_loc)
        endif
      endif

      ! ----------------------------------------------------------------
      ! tracers boundary conditions:
      ! ----------------------------------------------------------------
      if (ntrac.gt.0) then
        do k=1,ntrac
          ! ~~~~~~~~~
          ! Dirichlet
          ! ~~~~~~~~~
          if (typclt(k) == 1) then
            te = tu(k)
          ! ~~~~~~
          ! Neuman
          ! ~~~~~~
          elseif (typclt(k) == 2) then
            te = t(i,k)
          ! ~~~~~~~~
          ! Periodic
          ! ~~~~~~~~
          elseif (typclt(k) == 3) then
            if (i.eq.1) then
              te = t(nx,k)
            elseif (i.eq.nx) then
              te = t(1,k)
            endif
          else
            write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++'
            write(*,*) ' Unknown LEFT or RIGHT TRACERBOUNDARY CONDITION   '
            write(*,*) '++++++++++++++++++++++++++++++++++++++++++++++++++'
            stop
          endif
          ! ~~~~~~~
          ! outflow
          ! ~~~~~~~
          if (fh_bord*sgn.ge.0d0) then
            ft_bord = t(i,k)*fh_bord
          ! ~~~~~~
          ! inflow
          ! ~~~~~~
          else
            ft_bord = te*fh_bord
          endif
          if (i.eq.1) then
            flut_r(i-1,k) = flut_r(i-1,k) + ft_bord
          else
            flut_l(i,k) = flut_l(i,k) + ft_bord
          endif
        enddo
      endif
      ! ----------------------------------------------------------------
      return
      end subroutine
      ! ****************************************************************





      ! ****************************************************************
      subroutine flux_bc_sv(i, fhg, fqg, hgi, hdi, ugi, udi, &
     &                      zbgi, zbdi, bnd_flusrc, bnd_highord)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Compute boundary fluxes for the Shallow Water system
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: hydrostarec, &
     &                       fluh_l, fluh_src_l, fluh_r, fluh_src_r, &
     &                       fluq_l, fluq_src_l, fluq_r, fluq_src_r, &
     &                       variable_width, &
     &                       ordre, rec_vel, & 
     &                       corr_bp, corr_bm, &
     &                       corr_hp, corr_hm, &
     &                       corr_up, corr_um
      use module_fluxes_sv, only: flux_sv, flux_src_zb, flux_src_width
      implicit none
      integer, intent(in)          :: i, bnd_flusrc, bnd_highord
      real(kind=dp), intent(inout) :: fhg, fqg
      real(kind=dp)                :: fhd, fqd
      real(kind=dp)                :: fhg_src, fhd_src
      real(kind=dp)                :: fqg_src, fqd_src
      real(kind=dp), intent(in)    :: hgi, hdi, ugi, udi, zbgi, zbdi
      real(kind=dp)                :: hg, hd, ug, ud, zbg, zbd
      real(kind=dp)                :: dzp, dzm, hip, him, qg, qd
      real(kind=dp)                :: etag, etad, zip12
      real(kind=dp)                :: mc
      integer                      :: hydrec = 0
      logical                      :: rec_flag
      ! ----------------------------------------------------------------
      ! compute flu src in bc
      if (bnd_flusrc.eq.1) then
        hydrec = hydrostarec
      else
        hydrec = 0
      endif
      ! ----------------------------------------------------------------
      ! Left and right states
      hg = hgi
      hd = hdi
      ug = ugi
      ud = udi
      zbg = zbgi
      zbd = zbdi
      ! ----------------------------------------------------------------
      ! second order reconstruction
      ! ---------------------------
      if ((ordre.ge.2).and.(bnd_highord.ne.0)) then
        if ( zbg.lt.(hd+zbd) .and. zbd.lt.(hg+zbg) &
     &        .and. 2.d0*abs(corr_bp(i)).lt.hd   &
     &        .and. 2.d0*abs(corr_bp(i)).lt.hg   &
     &        .and. 2.d0*abs(corr_bm(i+1)).lt.hd &
     &        .and. 2.d0*abs(corr_bm(i+1)).lt.hg ) then
          ! not a wet dry interface: reconstructions
          rec_flag = .true.
          zbg = zbg + corr_bp(i)
          zbd = zbd + corr_bm(i+1)
          hg = hg + corr_hp(i)
          hd = hd + corr_hm(i+1)
          ! reconstruction of velocity or discharge
          if ((hd.gt.0.0d0).and.(hg.gt.0.0d0)) then
            if (rec_vel.eqv..true.) then
              ! velocity reconstruction
              ug = ug + corr_up(i)
              ud = ud + corr_um(i+1)
            else
              ! discharge reconstruction
              qg = hgi*ug + corr_up(i)
              qd = hdi*ud + corr_um(i+1)
              ug = qg/hg
              ud = qd/hd
            endif
          else
            hg = 0.0d0
            hd = 0.0d0
            ug = 0.0d0
            ud = 0.0d0
          endif
        else
          ! wet/dry interface: stay first order
          rec_flag = .false.
        endif
      endif
      
      ! hydrostatic reconstruction
      ! --------------------------
      ! Audusse & al. A fast and stable well-balanced scheme
      ! with hydrostatic reconstruction for shallow water flows
      if (hydrec.eq.1) then
        dzm = max(0.d0, zbd- zbg)
        him = max(0.d0, hg - dzm)
        dzp = max(0.d0, zbg- zbd)
        hip = max(0.d0, hd - dzp)
      ! Chen and Noelle. A new hydrostatic reconstruction
      ! scheme based on subcell reconstructions
      elseif (hydrec.eq.2) then
        etag = hg + zbg
        etad = hd + zbd
        zip12 = min(max(zbg, zbd), min(etag, etad))
        him = min(etag - zip12, hg)
        hip = min(etad - zip12, hd)
      else
        him = hg
        hip = hd
      endif
      ! 
      ! shallow water flux
      ! ------------------
      call flux_sv(mc, fhg, fhd, fqg, fqd, him, hip, ug, ud, zbg, zbd)
      ! left bnd (i=1 <-> fluh_cell(i+1) - flu_rigth)
      if (i.eq.1) then
        fluh_r(i-1) = fluh_r(i-1) + fhd
        fluq_r(i-1) = fluq_r(i-1) + fqd
      ! right bnd (i=nx <-> fluh_cell(i) + flu_left)
      else
        fluh_l(i) = fluh_l(i) + fhg
        fluq_l(i) = fluq_l(i) + fqg
      endif
      ! 
      ! bathy source
      ! ------------
      if (bnd_flusrc.eq.1) then
        call flux_src_zb(fhg_src, fhd_src, fqg_src, fqd_src, &
     &                   hg, hd, him, hip, zbg, zbd, ug, ud)
        ! left bnd 
        if (i.eq.1) then
          fluh_src_r(i-1) = fluh_src_r(i-1) + fhd_src
          fluq_src_r(i-1) = fluq_src_r(i-1) + fqd_src
          ! second order correction
          if (hydrostarec.ne.0 &
     &        .and. ordre.ge.2 & 
     &        .and. rec_flag.eqv..true.) then
            fluq_src_r(i-1) = fluq_src_r(i-1) - 0.5d0*g*(hd+hdi)*corr_bm(i)
          endif
        ! right bnd
        else
          fluh_src_l(i) = fluh_src_l(i) + fhg_src
          fluq_src_l(i) = fluq_src_l(i) + fqg_src
          ! second order correction
          if (hydrostarec.ne.0 &
     &        .and. ordre.ge.2 & 
     &        .and. rec_flag.eqv..true.) then
            fluq_src_l(i) = fluq_src_l(i) + 0.5d0*g*(hg+hgi)*corr_bp(i)
          endif
        endif
      endif ! endif flusrc
      !
      ! width source
      ! ------------
      if ((bnd_flusrc.eq.1).and.(variable_width.eqv..True.)) then
        call flux_src_width(i, fhg_src, fhd_src, fqg_src, fqd_src, &
     &                      hg, hd, ug, ud)
        ! left bnd
        if (i.eq.1) then
          fluh_src_r(i-1) = fluh_src_r(i-1) + fhd_src
          fluq_src_r(i-1) = fluq_src_r(i-1) + fqd_src
        ! right bnd
        else
          fluh_src_l(i) = fluh_src_l(i) + fhg_src
          fluq_src_l(i) = fluq_src_l(i) + fqg_src
        endif
      endif
      ! ----------------------------------------------------------------
      return
      end subroutine
      ! ****************************************************************





      ! ****************************************************************
      subroutine flux_bc_sve(i, fhg, fqg, fqsg, hgi, hdi, ugi, udi, &
     &                       zbgi, zbdi, qsgi, qsdi, &
     &                       bnd_flusrc, bnd_highord)
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      ! Compute boundary fluxes for the Shallow Water system
      ! ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      use module_data, only: hydrostarec, &
     &                       fluh_l, fluh_src_l, fluh_r, fluh_src_r, &
     &                       fluq_l, fluq_src_l, fluq_r, fluq_src_r, &
     &                       fluqsed_l, fluqsed_r, &
     &                       fluqsed_src_l, fluqsed_src_r, &
     &                       variable_width, &
     &                       ordre, rec_vel, & 
     &                       corr_bp, corr_bm, &
     &                       corr_hp, corr_hm, &
     &                       corr_up, corr_um
      use module_fluxes_sv,  only: flux_src_zb
      use module_fluxes_sve, only: flux_sve, flux_src_zb_sve, &
     &                             flux_src_width_sve
      implicit none
      integer, intent(in)          :: i, bnd_flusrc, bnd_highord
      real(kind=dp), intent(inout) :: fhg, fqg, fqsg
      real(kind=dp)                :: fhd, fqd, fqsd
      real(kind=dp)                :: fhg_src, fhd_src
      real(kind=dp)                :: fqg_src, fqd_src
      real(kind=dp)                :: fqsg_src, fqsd_src
      real(kind=dp), intent(in)    :: hgi, hdi, ugi, udi, zbgi, zbdi
      real(kind=dp), intent(in)    :: qsgi, qsdi
      real(kind=dp)                :: hg, hd, ug, ud, zbg, zbd
      real(kind=dp)                :: qsg, qsd
      real(kind=dp)                :: dzp, dzm, hip, him, qg, qd
      real(kind=dp)                :: etag, etad, zip12
      real(kind=dp)                :: lambda_roe (3)
      real(kind=dp)                :: A_roe (3,3)
      real(kind=dp)                :: D_roe (3,3)
      real(kind=dp)                :: mc
      integer                      :: hydrec = 0
      logical                      :: rec_flag
      ! ----------------------------------------------------------------
      ! compute flu src in bc
      if (bnd_flusrc.eq.1) then
        hydrec = hydrostarec
      else
        hydrec = 0
      endif
      ! ----------------------------------------------------------------
      ! Left and right states
      hg = hgi
      hd = hdi
      ug = ugi
      ud = udi
      zbg = zbgi
      zbd = zbdi
      qsg = qsgi
      qsd = qsdi
      ! ----------------------------------------------------------------
      ! second order reconstruction
      ! ---------------------------
      if ((ordre.ge.2).and.(bnd_highord.ne.0)) then
        if ( zbg.lt.(hd+zbd) .and. zbd.lt.(hg+zbg) &
     &        .and. 2.d0*abs(corr_bp(i)).lt.hd   &
     &        .and. 2.d0*abs(corr_bp(i)).lt.hg   &
     &        .and. 2.d0*abs(corr_bm(i+1)).lt.hd &
     &        .and. 2.d0*abs(corr_bm(i+1)).lt.hg ) then
          ! not a wet dry interface: reconstructions
          rec_flag = .true.
          zbg = zbg + corr_bp(i)
          zbd = zbd + corr_bm(i+1)
          hg = hg + corr_hp(i)
          hd = hd + corr_hm(i+1)
          ! reconstruction of velocity or discharge
          if ((hd.gt.0.0d0).and.(hg.gt.0.0d0)) then
            if (rec_vel.eqv..true.) then
              ! velocity reconstruction
              ug = ug + corr_up(i)
              ud = ud + corr_um(i+1)
            else
              ! discharge reconstruction
              qg = hgi*ug + corr_up(i)
              qd = hdi*ud + corr_um(i+1)
              ug = qg/hg
              ud = qd/hd
            endif
          else
            hg = 0.0d0
            hd = 0.0d0
            ug = 0.0d0
            ud = 0.0d0
          endif
        else
          ! wet/dry interface: stay first order
          rec_flag = .false.
        endif
      endif

      ! hydrostatic reconstruction
      ! --------------------------
      ! Audusse & al. A fast and stable well-balanced scheme
      ! with hydrostatic reconstruction for shallow water flows
      if (hydrec.eq.1) then
        dzm = max(0.d0, zbd- zbg)
        him = max(0.d0, hg - dzm)
        dzp = max(0.d0, zbg- zbd)
        hip = max(0.d0, hd - dzp)
      ! Chen and Noelle. A new hydrostatic reconstruction
      ! scheme based on subcell reconstructions
      elseif (hydrec.eq.2) then
        etag = hg + zbg
        etad = hd + zbd
        zip12 = min(max(zbg, zbd), min(etag, etad))
        him = min(etag - zip12, hg)
        hip = min(etad - zip12, hd)
      else
        him = hg
        hip = hd
      endif

      ! Flux SWE
      ! --------
      call flux_sve(mc, fhg, fhd, fqg, fqd, fqsg, fqsd, i, &
     &              him, hip, ug, ud, zbg, zbd, qsg, qsd, &
     &              lambda_roe, A_roe, D_roe)

      ! Flux update
      ! -----------
      ! left bnd (i=1 <-> fluh_cell(i+1) - flu_rigth)
      if (i.eq.1) then
        fluh_r(i-1) = fluh_r(i-1) + fhd
        fluq_r(i-1) = fluq_r(i-1) + fqd
        fluqsed_r(i-1) = fluqsed_r(i-1) + fqsd
      ! right bnd (i=nx <-> fluh_cell(i) + flu_left)
      else
        fluh_l(i) = fluh_l(i) + fhg
        fluq_l(i) = fluq_l(i) + fqg
        fluqsed_l(i) = fluqsed_l(i) + fqsg
      endif

      ! bathy source
      ! ------------
      if (bnd_flusrc.eq.1) then
        call flux_src_zb_sve(fhg_src, fhd_src, fqg_src, fqd_src, &
     &                       fqsg_src, fqsd_src, &
     &                       hg, hd, him, hip, zbg, zbd, &
     &                       lambda_roe, A_roe, D_roe)
        ! left bnd
        if (i.eq.1) then
          fluh_src_r(i-1) = fluh_src_r(i-1) + fhd_src
          fluq_src_r(i-1) = fluq_src_r(i-1) + fqd_src
          fluqsed_src_r(i-1) = fluqsed_src_r(i-1) + fqsd_src
          ! second order correction
          if (hydrostarec.ne.0 &
     &        .and. ordre.ge.2 & 
     &        .and. rec_flag.eqv..true.) then
            fluq_src_r(i-1) = fluq_src_r(i-1) &
     &                      - 0.5d0*g*(hd+hdi)*corr_bm(i)
          endif
        ! right bnd
        else
          fluh_src_l(i) = fluh_src_l(i) + fhg_src
          fluq_src_l(i) = fluq_src_l(i) + fqg_src
          fluqsed_src_l(i) = fluqsed_src_r(i) + fqsg_src
          ! second order correction
          if (hydrostarec.ne.0 &
     &        .and. ordre.ge.2 & 
     &        .and. rec_flag.eqv..true.) then
            fluq_src_l(i) = fluq_src_l(i) &
     &                    + 0.5d0*g*(hg+hgi)*corr_bp(i)
          endif
        endif
      endif
      ! 
      ! width source
      ! ------------
      if ((bnd_flusrc.eq.1).and.(variable_width.eqv..True.)) then
        call flux_src_width_sve(fhg_src, fhd_src, fqg_src, fqd_src, &
     &                          fqsg_src, fqsd_src, i, &
     &                          hg, hd, ug, ud, qsg, qsd, &
     &                          lambda_roe, A_roe, D_roe)
        ! left bnd
        if (i.eq.1) then
          fluh_src_r(i-1) = fluh_src_r(i-1) + fhd_src
          fluq_src_r(i-1) = fluq_src_r(i-1) + fqd_src
          fluqsed_src_r(i-1) = fluqsed_src_r(i-1) + fqsd_src
        ! right bnd
        else
          fluh_src_l(i) = fluh_src_l(i) + fhg_src
          fluq_src_l(i) = fluq_src_l(i) + fqg_src
          fluqsed_src_l(i) = fluqsed_src_l(i) + fqsg_src
        endif
      endif
      ! ----------------------------------------------------------------
      return
      end subroutine
      ! ****************************************************************




      end module
      ! ****************************************************************
