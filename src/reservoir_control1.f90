      module reservoir_routing_module
      use hydrograph_module, only : hyd_output
      use reservoir_module1, only : reservoir_data, reservoir1
      implicit none
      private
      public :: route_reservoir, write_reservoir

      contains

      pure subroutine route_reservoir (inflow, properties, precip_mm, pet_mm, outflow, residence, trap_eff)
        type (hyd_output), intent(in) :: inflow
        type (reservoir_data), intent(in) :: properties
        real, intent(in) :: precip_mm, pet_mm
        type (hyd_output), intent(out) :: outflow
        real, intent(out) :: residence, trap_eff
        real :: precip_m3, evap_m3

        !! calculate Brune trap efficiency (deposition)
        residence = 0.
        if (inflow%flo > 1.) then
          !! ha-m / m3
          residence = 10000. * properties%pvol / inflow%flo
          trap_eff = residence / (.012 + 1.02 * residence)
        else
          trap_eff = 0.
        end if

        !! assume outflow = inflow - evap + precip
        evap_m3 =  10. * pet_mm * properties%psa         !m3=10*ha*mm
        precip_m3 =  10. * precip_mm * properties%psa    !m3=10*ha*mm
        !! limit evaporation to inflow plus precipitation (no negative outflow)
        outflow%flo = Max (0., inflow%flo - evap_m3 + precip_m3)

        !! sediment and constituents leaving reservoir
        outflow%sed = (1. - trap_eff) * inflow%sed
        outflow%orgn = (1. - trap_eff) * inflow%orgn
        outflow%sedp = (1. - trap_eff) * inflow%sedp
        outflow%no3 = inflow%no3
        outflow%solp = inflow%solp

        outflow%nh3 = 0.
        outflow%no2 = 0.
      end subroutine route_reservoir

      subroutine write_reservoir (ires, reservoir, inflow, outflow, residence, trap_eff)
        integer, intent(in) :: ires
        type (reservoir1), intent(in) :: reservoir
        type (hyd_output), intent(in) :: inflow, outflow
        real, intent(in) :: residence, trap_eff

  300   format((I4,4x1A,1F16.4),*(8x,1a16,8G16.4,2x))
        write (1977, 300) ires, reservoir%name, reservoir%area_ha,  &
            ' INFLOW     ', inflow,                              &
            ' OUTFLOW    ', outflow
  !!    res_flo.out file
        write (1987,*) ires, reservoir, inflow%flo, residence, trap_eff
      end subroutine write_reservoir
      end module reservoir_routing_module

      subroutine reservoir_control1 (iob)
      use reservoir_module1, only : res1
      use hydrograph_module, only : ob, iwst
      use climate_module1, only : cli
      use reservoir_routing_module, only : route_reservoir, write_reservoir
      implicit none

      integer, intent(in) :: iob
      integer :: ires
      real :: residence, trap_eff

      ires = ob(iob)%num
      iwst = ob(iob)%wst
      res1(ires)%area_ha = ob(iob)%area_ha
      call route_reservoir (ob(iob)%hin, res1(ires)%res_db, cli(iwst)%precip_mm, cli(iwst)%pet_mm, &
                            ob(iob)%hd(1), residence, trap_eff)
      call write_reservoir (ires, res1(ires), ob(iob)%hin, ob(iob)%hd(1), residence, trap_eff)
      end subroutine reservoir_control1
