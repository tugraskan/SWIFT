      module channel_routing_module
      use channel_module1, only : channel1
      use hydrograph_module, only : hyd_output, cha_exco_del_ratios, &
                                    operator(+), operator(-), operator(*), operator(**)
      implicit none
      private
      public :: channel_diagnostics, route_channel, write_channel

      type channel_diagnostics
        type (hyd_output) :: undiverted
        real :: b_exp, vel_tot, vel_crit, cohesion
        real :: e_days, rad_curv, arc_len, ebank_t
        real :: ebank_m, w_yr, qcms, str_pow
        real :: str_pow_cr, sedcap_ppm, sedcap_t, vel_crit_bd
        real :: ebtm_t, ebtm_m, d_yr, fp_sed_conc
        real :: trap_eff, depo_fr, fpwidth_km, fpdepo_mm
      end type channel_diagnostics

      contains

      ! The channel clamps inflow and some geometry fields. Keep those changes
      ! visible to the watershed reports that read the same objects.
      subroutine route_channel (inflow, reach, delivery_ratios, diversion_fraction, outflow, budget, diagnostics)
      type (hyd_output), intent(inout) :: inflow
      type (channel1), intent(inout) :: reach
      type (hyd_output), intent(in) :: delivery_ratios
      real, intent(in) :: diversion_fraction
      type (hyd_output), intent(out) :: outflow
      type (cha_exco_del_ratios), intent(inout) :: budget
      type (channel_diagnostics), intent(out) :: diagnostics
      real :: trap_eff                  !frac       |sediment flood plain trap efficiency
      real :: depo_fr                   !frac       |fraction of sediment entering the flood plain that is deposited
      real :: fp_sed_conc               !frac       |annual sediment in flood plain flow
      real :: ch_flo                    !frac       |annual flow in channel flow
      real :: rad_curv                  !           |radius of curvature
      real :: e_days                    !days       !days for calculating bank erosion
      real :: arc_len                   !m          |arc length
      real :: ebank_t                   !t          |bank erosion in tons
      real :: ebank_m                   !m          |bank erosion in meters
      real :: d50_m                     !m          |median bed particle size
      real :: str_pow                   !           |stream power
      real :: str_pow_cr                !           |critical stream power to initiate transport
      real :: sedcap_ppm                !ppm        |sediment transport capacity in ppm
      real :: sedcap_t                  !t          |sediment transport capacity in tons
      real :: ebtm_t                    !t          |bed erosion in tons
      real :: ebtm_m                    !m          |bed erosion in meters
      real :: qcms                      !m3/s       |flow rate at bankfull
      real :: hyd_rad                   !m          |hydraulic radius
      real :: xarea                     !m2         |cross sectional area
      real :: b_exp                     !           |exponent on v/vcr
      real :: vel                       !m/s        |flow velocity
      real :: vel_bend                  !m/s        |flow velocity in meander bend
      real :: vel_tot                   !m/s        |mean flow velocity
      real :: vel_crit                  !m/s        |critical flow velocity to initiate bank movement
      real :: vel_crit_bd               !m/s        |critical flow velocity to initiate bed movement
      real :: ttime                     !hr         |travel time through the reach - currently at bankfull
      real :: cohesion                  !??         |soil cohesion
      real :: veg                       !           |cover factor
      real :: fpdepo_mm                 !mm         |flood plain sediment deposition
      real :: fpwidth_km                !mm         |flood plain width
      real :: w_yr                      !           |widths of bank erosion per year
      real :: d_yr                      !           |depths of downcutting per year
      real :: n_mann                    !           |mannings n adjusted for slope for small channels
      real :: d_part                    !mm         |suspended particle size
      real :: vel_fall                  !m/h        |fall velocity
      real :: dep_fall                  !m          |depth of particle fall
      real :: del_rto                   !frac       |delivery of suspended sediment through reach
      real :: q_sed_ppm                 !ppm        |bed transport - ppm
      real :: conc_chng                 !frac       |change in concentration of instream nutrient transformations
      real :: q_mean                    !m3/s       |mean annual flow rate
      real :: q1                        !m3/s       |flow rate exceeded 1% of the time (Q1)
      real :: q_bf                      !m3/s       |in-channel flow capacity at bankfull depth
      real :: flo_dep                   !m          |flow depth at Q1, capped at bankfull
      real :: sed_rem                   !t          |sediment left after flood plain deposition

      !! limit inflow to zero before routing
      inflow%flo = Max (0., inflow%flo)
      inflow%sed = Max (0., inflow%sed)
      inflow%orgn = Max (0., inflow%orgn)
      inflow%sedp = Max (0., inflow%sedp)
      inflow%no3 = Max (0., inflow%no3)
      inflow%solp = Max (0., inflow%solp)
      inflow%nh3 = Max (0., inflow%nh3)
      budget%fp_dep = hyd_output()
      budget%bed_dep = hyd_output()
      budget%bank_ero = hyd_output()
      budget%bed_ero = hyd_output()
      budget%trans = hyd_output()

      !! calculate flood plain deposition and losses
      !! calculate sediment concentration at bankfull (Q1) using sediment rating curve exp
      fp_sed_conc = (reach%sed%q1_qm) ** reach%sed%rcurv_exp
      !! fraction overbank sediment deposited - based on fall velocity and days inundated
      trap_eff = 1.2 * exp(-0.424 * reach%sed%fp_inun_days)
      trap_eff = 0.24 * log(reach%sed%fp_inun_days) + 0.1
      !! calculate deposition and outflow
      depo_fr = reach%sed%fp_flo_fr * fp_sed_conc * trap_eff
      depo_fr = amax1(0., depo_fr)
      depo_fr = amin1(1., depo_fr)
      !! flood plain deposits sediment and particulate n and p only
      budget%fp_dep%sed = depo_fr * inflow%sed
      !! don't deposit all the organics with the sediment
      budget%fp_dep%orgn = reach%sed%n_dep_fr * depo_fr * inflow%orgn
      budget%fp_dep%sedp = reach%sed%p_dep_fr * depo_fr * inflow%sedp
      budget%fp_dep%nh3 = 0.

      !! compute flow rate at bankfull - assume rectangular
      xarea = reach%dat%chw * reach%dat%chd
      hyd_rad = xarea / (reach%dat%chw + 2. * reach%dat%chd)
      !! adjust n for small order streams < 10 km2
      n_mann = reach%dat%chn

      !***tu check and assign value if %dat%chs is 0
      if (reach%dat%chs < .00001) then
          reach%dat%chs = .00001
      end if

      !! mean flow and q1 (m3/s) from the annual volume (m3/yr)
      !! velocity at q1 from manning's equation, depth capped at bankfull
      q_mean = inflow%flo / 31536000.
      q1 = reach%sed%q1_qm * q_mean
      q_bf = xarea * hyd_rad ** .6666 * Sqrt(reach%dat%chs) / (n_mann + 0.0001)
      if (q1 >= q_bf) then
        flo_dep = reach%dat%chd
        qcms = q_bf
      else
        flo_dep = manning_depth (q1, reach%dat%chw, reach%dat%chd,             &
                                                     reach%dat%chs, n_mann + 0.0001)
        qcms = q1
      end if
      if (flo_dep > 0.) then
        vel = qcms / (reach%dat%chw * flo_dep)
      else
        vel = 0.
      end if

      !***tu reach%dat%ch_clay over 65 giving floating point error quick fix
      if (reach%dat%ch_clay > 65) then
          reach%dat%ch_clay = 65
      end if

      !! calculate bank erosion
      b_exp = 12.3 / sqrt (reach%dat%ch_clay + 1.)
      b_exp = min (3.5, b_exp)

      reach%dat%sinu = Max (1.0, reach%dat%sinu)

      rad_curv = (12. * reach%dat%chw * reach%dat%sinu ** 1.5) /        &
                                       (13. * (reach%dat%sinu - 0.999) ** 0.5)
      vel_bend = vel * (1. / rad_curv + 1.)
      vel_tot = 0.33 * vel_bend + 0.66 * vel
      vel_tot = vel_bend
      cohesion = (-87.1 + (42.82 * reach%dat%ch_clay) - (0.267 * reach%dat%ch_clay ** 2.) &
                                     + (0.029 * reach%dat%ch_clay ** 3.)) * 2.
      cohesion = (15. / (15.3 - 0.438 * reach%dat%ch_clay + 0.0044 * reach%dat%ch_clay ** 2.)) * 1000.
      cohesion = amax1 (1000., cohesion)    !min 1000 for sandy soils
      veg = exp (-5. * reach%dat%chd) * reach%dat%cov                              !function of cover factor

      !***tu check and assign value if %dat%ch_bd is <1 prevents floating error
      if (reach%dat%ch_bd < 1.) then
          reach%dat%ch_bd = 1.
      end if

      vel_crit = log10 (8.8 * reach%dat%chd / 0.004) * (0.0004 * ((reach%dat%ch_bd *     &
                        1000. - 1000.) * 9.81 * 0.004 + 0.021 * cohesion + veg)) ** 0.5
      e_days = 3.65     !assume 1% of time (q1 flows)
      if (vel_tot > vel_crit) then
        ebank_m = 0.0024 * e_days * (vel_tot / vel_crit) ** b_exp
      else
        ebank_m = 0.
      end if

      !! calc mass of sediment eroded -> t = bankcut (m) * depth (m) * lengthcut (m) * bd (t/m3)
      !! arc length = 0.33 * meander wavelength * sinuosity  -> protected length
      arc_len = 0.33 *  (12. * reach%dat%chw) * reach%dat%sinu
      ebank_t = ebank_m * reach%dat%chd * arc_len * reach%dat%ch_bd
      !! assume 20% is sand and the remainder is washload - need to make a function of d50 or input sand in bank
      budget%bank_ero%sed = 0.8 * ebank_t
      budget%bank_ero%nh3 = 0.2 * ebank_t       !using nh3 for bedload
      !! calculate bank erosion associated nutrients - ppm
      budget%bank_ero%orgn = budget%bank_ero%sed * reach%dat%n_conc / 1000.
      budget%bank_ero%sedp = (1. - reach%dat%p_bio) * budget%bank_ero%sed * reach%dat%p_conc / 1000.
      budget%bank_ero%no3 = 0.
      budget%bank_ero%solp = reach%dat%p_bio * budget%bank_ero%sed * reach%dat%p_conc / 1000.
      budget%bank_ero%no2 = 0.

      !! assume sand in bank is deposited and rest is washload

      !!calculate bed erosion
      d50_m = reach%dat%d50 / 1000.
      str_pow = 9810. * qcms * reach%dat%chs   !/ reach%dat%chw !stream power
      str_pow_cr = 100. * (16.2 * d50_m) ** 1.5     !.1*1000. (2.65-1_*9.81*d50)**1.5
      if (str_pow > str_pow_cr) then
      !! Lammers and Bledsoe - ppm
        q_sed_ppm = 0.0214 * (str_pow - str_pow_cr) ** 1.5 * (d50_m ** -1) * (qcms ** -0.833)
      else
        q_sed_ppm = 0.0
      end if
      !! transport capacity (ppm and t)
      sedcap_ppm = q_sed_ppm
      sedcap_t = 0.0027 * qcms * q_sed_ppm * reach%dat%chw
      !! check if > incoming sediment
      vel_crit_bd = 0.
      if (sedcap_t * e_days > inflow%sed + inflow%nh3) then
        reach%dat%d50_sub = 20.
        vel_crit_bd = 0.293 * (reach%dat%d50_sub) ** 0.5
        if (vel_tot > vel_crit_bd) then
          !! downcutting of bottom sub surface (below deposited sand)
          e_days = 1.825    !assume Q0.5 does downcutting
          ebtm_m = 0.0024 * e_days * (vel_tot / vel_crit_bd) ** 1.5
        else
          ebtm_m = 0.
        end if
      else
        ebtm_m = 0.
      end if
      !! t = m * (t/m3 * m * km * 1000 m/km)
      ebtm_t = ebtm_m * (reach%dat%ch_bd * reach%dat%chw * reach%dat%chl * 1000.)

      !! calculate channel deposition based on fall velocity - SWRRB book
      !! assume particle size = 0.03 mm -- median silt size
      d_part = 0.002
      vel_fall = 411. * d_part ** 2     ! m/h
      ttime = reach%dat%chl / (3.6 * (vel + 0.01))      !km / m/s * 1000m/km * h/3600s
      dep_fall = vel_fall * ttime
      !! assume bankfull flow depth
      if (dep_fall < reach%dat%chd) then
        del_rto = 1. - .5 * dep_fall / reach%dat%chd
      else
        del_rto = .5 * reach%dat%chd / dep_fall
      end if
      !! channel deposition from the sediment left after flood plain deposition
      sed_rem = inflow%sed - budget%fp_dep%sed
      budget%bed_dep%sed = (1. - del_rto) * sed_rem
      budget%bed_dep%orgn = reach%sed%n_dep_fr * (1. - del_rto) *                     &
                                          (inflow%orgn - budget%fp_dep%orgn)
      budget%bed_dep%sedp = reach%sed%p_dep_fr * (1. - del_rto) *                     &
                                          (inflow%sedp - budget%fp_dep%sedp)

      !! calculate in channel nutrient losses -  input delivery ratio
      ch_flo = 1. - reach%sed%fp_flo_fr
      budget%ch_rout = delivery_ratios ** (ch_flo * inflow)

      !! calculate in channel nutrient transformations
      ttime = reach%dat%chl / (3.6 * (vel + 0.01))      !hr = km/(3.6*m/s)
      ttime = Min (24., ttime)
      conc_chng = 1. - exp(-reach%sed%ch_nsol_part * ttime)
      budget%trans%no3 = -conc_chng * inflow%no3
      budget%trans%orgn = -budget%trans%no3
      conc_chng = 1. - exp(-reach%sed%ch_psol_part * ttime)
      budget%trans%solp = -conc_chng * inflow%solp
      budget%trans%sedp = -budget%trans%solp

      !! calculate bed erosion associated nutrients - ppm
      budget%bed_ero%orgn = budget%bed_ero%sed * reach%dat%n_conc
      budget%bed_ero%sedp = (1. - reach%dat%p_bio) * budget%bed_ero%sed * reach%dat%p_conc
      budget%bed_ero%no3 = 0.
      budget%bed_ero%solp = reach%dat%p_bio * budget%bed_ero%sed * reach%dat%p_conc
      budget%bed_ero%nh3 = ebtm_t      !using nh3 for bedload
      budget%bed_ero%no2 = 0.

      !! sediment leaving channel
      !! subtract bed deposition, no constituent below zero
      outflow = inflow + budget%bank_ero + budget%bed_ero - budget%fp_dep    &
                                                   - budget%bed_dep + budget%trans
      outflow%flo = Max (0., outflow%flo)
      outflow%sed = Max (0., outflow%sed)
      outflow%orgn = Max (0., outflow%orgn)
      outflow%sedp = Max (0., outflow%sedp)
      outflow%no3 = Max (0., outflow%no3)
      outflow%solp = Max (0., outflow%solp)
      outflow%nh3 = Max (0., outflow%nh3)

      diagnostics%undiverted = outflow
      if (diversion_fraction > 0.) outflow = (1. - diversion_fraction) * outflow

      w_yr = ebank_m / reach%dat%chw
      d_yr = ebtm_m / reach%dat%chd
      fpwidth_km = 0.000012 * (100. * reach%area_ha) ** 0.982 !Beighley and Gummadi, ESPL
      fpdepo_mm = budget%fp_dep%sed / (1000. * fpwidth_km *  reach%dat%chl * reach%dat%ch_bd)

      diagnostics%b_exp = b_exp
      diagnostics%vel_tot = vel_tot
      diagnostics%vel_crit = vel_crit
      diagnostics%cohesion = cohesion
      diagnostics%e_days = e_days
      diagnostics%rad_curv = rad_curv
      diagnostics%arc_len = arc_len
      diagnostics%ebank_t = ebank_t
      diagnostics%ebank_m = ebank_m
      diagnostics%w_yr = w_yr
      diagnostics%qcms = qcms
      diagnostics%str_pow = str_pow
      diagnostics%str_pow_cr = str_pow_cr
      diagnostics%sedcap_ppm = sedcap_ppm
      diagnostics%sedcap_t = sedcap_t
      diagnostics%vel_crit_bd = vel_crit_bd
      diagnostics%ebtm_t = ebtm_t
      diagnostics%ebtm_m = ebtm_m
      diagnostics%d_yr = d_yr
      diagnostics%fp_sed_conc = fp_sed_conc
      diagnostics%trap_eff = trap_eff
      diagnostics%depo_fr = depo_fr
      diagnostics%fpwidth_km = fpwidth_km
      diagnostics%fpdepo_mm = fpdepo_mm
      end subroutine route_channel

      subroutine write_channel (icha, reach, inflow, outflow, budget, diversion_fraction, diagnostics)
      integer, intent(in) :: icha
      type (channel1), intent(in) :: reach
      type (hyd_output), intent(in) :: inflow, outflow
      type (cha_exco_del_ratios), intent(in) :: budget
      real, intent(in) :: diversion_fraction
      type (channel_diagnostics), intent(in) :: diagnostics
      type (hyd_output) :: undiverted

  300 format((I4,4x1A,1F16.4),*(8x,1a16,8G16.4,2x))

      if (diversion_fraction > 0.) then
        undiverted = diagnostics%undiverted
        write (1990, '(I6, 2x, A16, 7G14.5)') icha, reach%name, &
          diversion_fraction * undiverted%flo, diversion_fraction * undiverted%sed, &
          diversion_fraction * undiverted%orgn, diversion_fraction * undiverted%sedp, &
          diversion_fraction * undiverted%no3, diversion_fraction * undiverted%solp
      end if

      write (1979, 300) icha, reach%name, reach%area_ha, &
          ' INFLOW     ', inflow,          &
          ' OUTFLOW    ', outflow,        &
          ' BANK       ', budget%bank_ero,  &
          ' BED        ', budget%bed_ero,   &
          ' BED DEP    ', budget%bed_dep,   &
          ' FP DEP     ', budget%fp_dep

      !! bank parameter output
      write (1988, *) icha, reach%name, reach%area_ha, reach%dat%chw, reach%dat%chl,    &
          reach%dat%ch_bd, diagnostics%b_exp, reach%dat%ch_clay, reach%dat%sinu, diagnostics%vel_tot, diagnostics%vel_crit,      &
          diagnostics%cohesion, diagnostics%e_days, diagnostics%rad_curv, diagnostics%arc_len, &
          diagnostics%ebank_t, diagnostics%ebank_m, diagnostics%w_yr
          !outflow%sed, outflow%nh3

      !! bed parameter output
      write (1985, *) icha, reach%name, reach%area_ha, reach%dat%chw, reach%dat%chd,    &
          reach%dat%chl, reach%dat%d50_sub, diagnostics%qcms, diagnostics%str_pow, diagnostics%str_pow_cr, &
          diagnostics%sedcap_ppm, diagnostics%sedcap_t, &
          diagnostics%vel_tot, diagnostics%vel_crit_bd, &
          diagnostics%ebtm_t, diagnostics%ebtm_m, diagnostics%d_yr
          !outflow%nh3

      !! flood plain parameter output
            write (1986, *) icha, reach%name, reach%area_ha, reach%sed%q1_qm,                      &
          reach%sed%rcurv_exp, reach%sed%fp_inun_days, reach%sed%fp_flo_fr, diagnostics%fp_sed_conc,     &
          diagnostics%trap_eff, diagnostics%depo_fr, diagnostics%fpwidth_km, &
          inflow%sed, budget%fp_dep%sed, diagnostics%fpdepo_mm

      end subroutine write_channel

      !! depth (m) at which a rectangular channel of width w (m), bankfull depth d (m), slope s
      !! and Manning's n carries flow q (m3/s); bisection, q below bankfull capacity
      real function manning_depth (q, w, d, s, n)
        real, intent (in) :: q, w, d, s, n
        real :: lo, hi, h, qh
        integer :: it
        manning_depth = 0.
        if (q <= 0.) return
        lo = 0.
        hi = d
        do it = 1, 60
          h = 0.5 * (lo + hi)
          qh = w * h * (w * h / (w + 2. * h)) ** .6666 * Sqrt(s) / n
          if (qh > q) then
            hi = h
          else
            lo = h
          end if
        end do
        manning_depth = 0.5 * (lo + hi)
      end function manning_depth

      end module channel_routing_module

      subroutine cha_control1 (iob)
      use channel_module1, only : cha1, cha_div_fr, cal_bso
      use hydrograph_module, only : ob, cha2, cha_dr
      use channel_routing_module, only : channel_diagnostics, route_channel, write_channel
      implicit none

      integer, intent(in) :: iob
      integer :: icha
      type (channel_diagnostics) :: diagnostics

      icha = ob(iob)%num
      cha1(icha)%area_ha = ob(iob)%area_ha
      cha1(icha)%name = ob(iob)%name
      call route_channel (ob(iob)%hin, cha1(icha), cha_dr(icha)%instr_dr, cha_div_fr(icha), &
                          ob(iob)%hd(1), cha2(icha), diagnostics)
      call write_channel (icha, cha1(icha), ob(iob)%hin, ob(iob)%hd(1), cha2(icha), cha_div_fr(icha), diagnostics)

      !!!! chan wyr and fp dep sums
      cal_bso%sum_wyr = cal_bso%sum_wyr + diagnostics%w_yr
      cal_bso%sum_fpdep = cal_bso%sum_fpdep + diagnostics%fpdepo_mm ! mm
      cal_bso%fparea = cal_bso%fparea +  (cha1(icha)%dat%chl * diagnostics%fpwidth_km * 5) !km
      cal_bso%fpdep_mean =  cal_bso%sum_fpdep / cal_bso%fparea
      end subroutine cha_control1
