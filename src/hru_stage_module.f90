      module hru_stage_module

!!    ~ ~ ~ PURPOSE ~ ~ ~
!!    HRU path split into the three program stages:
!!      input       - hru_read_dat, hru_read_exco      (parse hru_dat.swf, hru_exco.swf)
!!      calculation - hru_annual_loads                 (export coefficients -> annual loads)
!!      output      - hru_loads_to_per_ha, hru_write_ex_row  (hru_ex.out)
!!    The routines receive their inputs as arguments and return results;
!!    proc_hru and output_hru keep the original call order and side effects.

      use hydrograph_module, only : hyd_output, hru_export_coefficients
      use hru_module1, only : hydrologic_response_unit1

      implicit none

      private
      public :: hru_read_dat, hru_read_exco, hru_annual_loads
      public :: hru_loads_to_per_ha, hru_write_ex_row

      contains

      !! read hru_dat.swf: title, count, header, units, then one record per HRU
      !! (id, name, lum, slope, hsg, surf_stor, dr). Records are stored at the id
      !! given in the file; reading stops at end of file.
      subroutine hru_read_dat (fname, nhru, dat)
        character(len=*), intent (in) :: fname
        integer, intent (in) :: nhru
        type (hydrologic_response_unit1), dimension(:), intent (inout) :: dat
        character (len=80) :: titldum
        integer :: ihru_db, ihru, i, k, eof

        open (107,file = fname,recl=1200)
        read (107,*) titldum
        read (107,*) ihru_db
        read (107,*) titldum   !header
        read (107,*) titldum   !units

        do ihru = 1, nhru
          read (107,*,iostat=eof) i
          if (eof < 0) exit
          backspace (107)
          read (107,*,iostat=eof) k, dat(i)%name, dat(i)%lum, dat(i)%slope,   &
                               dat(i)%hsg, dat(i)%surf_stor, dat(i)%dr
          if (eof < 0) exit
        end do
        close (107)
      end subroutine hru_read_dat

      !! read hru_exco.swf in the one-line layout: HRU id followed by five groups
      !! of (process label, flo, sed, orgn, sedp, no3, solp, nh3, no2). Labels are
      !! placeholders; the process order is fixed (tot, perc, sur, lat, til).
      subroutine hru_read_exco (fname, nhru, ex)
        character(len=*), intent (in) :: fname
        integer, intent (in) :: nhru
        type (hru_export_coefficients), dimension(:), intent (inout) :: ex
        character (len=80) :: titldum
        character (len=32) :: hru_category
        integer :: ihru_db, ihru, i, ipro, eof

        open (107,file = fname,recl=1200)
        read (107,*) titldum
        read (107,*) ihru_db
        read (107,*) titldum   !header
        read (107,*) titldum   !units

        do ihru = 1, nhru
          read (107,*,iostat=eof) i, &
            (hru_category, ex(i)%runoff(ipro)%flo, ex(i)%runoff(ipro)%sed, &
             ex(i)%runoff(ipro)%orgn, ex(i)%runoff(ipro)%sedp, ex(i)%runoff(ipro)%no3,&
             ex(i)%runoff(ipro)%solp, ex(i)%runoff(ipro)%nh3, ex(i)%runoff(ipro)%no2, ipro = 1, 5)
          if (eof < 0) exit
        end do
        close (107)
      end subroutine hru_read_exco

      !! annual loads for the five processes (tot, perc, sur, lat, til) of one HRU
      !!   flo  m3 = yield ratio * precip (mm) * area (ha) * 10
      !!   sed  t  = conc (mg/L) * flo / 1,000,000
      !!   nutrients kg = conc (mg/L) * flo / 1000
      !! channels route no ammonium or nitrite, so nh3 and no2 are added to no3
      pure function hru_annual_loads (ex, precip_mm, area_ha) result (hd)
        type (hru_export_coefficients), intent (in) :: ex
        real, intent (in) :: precip_mm
        real, intent (in) :: area_ha
        type (hyd_output), dimension(5) :: hd
        real :: runoff_mm
        integer :: ipro

        do ipro = 1, 5
          runoff_mm = ex%runoff(ipro)%flo * precip_mm
          hd(ipro)%flo = runoff_mm *  area_ha * 10.
          hd(ipro)%sed = ex%runoff(ipro)%sed * hd(ipro)%flo / 1000000.
          hd(ipro)%orgn = ex%runoff(ipro)%orgn * hd(ipro)%flo / 1000.
          hd(ipro)%sedp = ex%runoff(ipro)%sedp * hd(ipro)%flo / 1000.
          hd(ipro)%no3 = ex%runoff(ipro)%no3 * hd(ipro)%flo / 1000.
          hd(ipro)%solp = ex%runoff(ipro)%solp * hd(ipro)%flo / 1000.
          hd(ipro)%nh3 = ex%runoff(ipro)%nh3 * hd(ipro)%flo / 1000.
          hd(ipro)%no2 = ex%runoff(ipro)%no2 * hd(ipro)%flo / 1000.
          hd(ipro)%no3 = hd(ipro)%no3 + hd(ipro)%nh3 + hd(ipro)%no2
          hd(ipro)%nh3 = 0.
          hd(ipro)%no2 = 0.
        end do
      end function hru_annual_loads

      !! convert loads to depth and per-area values: m3 -> mm, t or kg -> per ha.
      !! nh3 and no2 are divided by 1000, not by area (legacy; both are zero here)
      pure function hru_loads_to_per_ha (hd, area_ha) result (hd_ha)
        type (hyd_output), intent (in) :: hd
        real, intent (in) :: area_ha
        type (hyd_output) :: hd_ha
        hd_ha%flo = hd%flo / (area_ha * 10.)
        hd_ha%sed = hd%sed / area_ha
        hd_ha%orgn = hd%orgn / area_ha
        hd_ha%sedp = hd%sedp / area_ha
        hd_ha%no3 = hd%no3 / area_ha
        hd_ha%solp = hd%solp / area_ha
        hd_ha%nh3 = hd%nh3 / 1000.
        hd_ha%no2 = hd%no2 / 1000.
      end function hru_loads_to_per_ha

      !! write one HRU row of hru_ex.out
      subroutine hru_write_ex_row (iunit, ihru, area_ha, hd)
        integer, intent (in) :: iunit
        integer, intent (in) :: ihru
        real, intent (in) :: area_ha
        type (hyd_output), dimension(5), intent (in) :: hd

  300   format((A4,I12,F16.4),4x,*(1a16,8G16.4,6x))                             !hru format

        write (iunit, 300) ' HRU ', ihru, area_ha, &
          ' TOTAL      ', hd(1), &
          ' PERCO      ', hd(2), &
          ' SURFACE    ', hd(3), &
          ' LATERAL    ', hd(4), &
          ' TILE       ', hd(5)
      end subroutine hru_write_ex_row

      end module hru_stage_module
