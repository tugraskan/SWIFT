      subroutine output_hru
    
      use hru_module1
      use hydrograph_module  !, only : sp_ob, sp_ob1, ob, hru_ex, hru_dr, hru_bmp
      use input_file_module
      use hru_stage_module, only : hru_loads_to_per_ha, hru_write_ex_row
    
      implicit none
      
      integer :: ihru           !none       |hru counter
      integer :: i              !none       |counter
      integer :: ipro           !none       |process counter
      
      
      200   format((A4,10x1A5,6x1A5),6x,5(1a16,6x,8a16))                            !header format                               
            
      !! open hru.dat file
      open (1984,file="hru_ex.out",recl=1200)
      
      write (1984,*) bsn%name, prog                                                 !write file name      
      write (1984, 200) obj_hdr%num, obj_hdr%name,  &                               !write header
          obj_hdr%area, &
          ' TOTAL      ', hdr_exco, ' PERCO      ', hdr_exco, &
          ' SURFACE    ', hdr_exco, ' LATERAL    ', hdr_exco, &
          ' TILE       ', hdr_exco
          
      write (1984, 200) " --  ", " --  ", " ha  ",  &                               !write header units
          ('---        ', hdr_exco_unt,    i = 1, 5)               
      
      !! write hru data
      do ihru = 1, sp_ob%hru
        
        !! ob()%hd is replaced by per-area values here; output_basin, output_lsu
        !! and object_output read the converted values (legacy order, kept)
        do ipro = 1, 5
          ob(ihru)%hd(ipro) = hru_loads_to_per_ha (ob(ihru)%hd(ipro), hru_dat(ihru)%area_ha)
        end do
       
        call hru_write_ex_row (1984, ihru, hru_dat(ihru)%area_ha, ob(ihru)%hd(1:5))
          
      end do
      

      
      close (1984)
      
	  return
      end subroutine output_hru