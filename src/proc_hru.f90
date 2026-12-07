      subroutine proc_hru
    
      use hru_module1
      use climate_module1
      use hydrograph_module, only : sp_ob, sp_ob1, ob, hru_ex, hru_dr, hru_bmp
      use input_file_module
      use hru_stage_module, only : hru_read_dat, hru_read_exco, hru_annual_loads
    
      implicit none
      
      integer :: ihru           !none       |hru counter
      integer :: iob            !none       |object counter
      integer :: ihru_db        !none       |number of hru data
      integer :: ipro           !none       |number of process (total runoff,surf,perc,lat,tile)
      integer :: iwst           !none       |precip gage number
      integer :: i, k           !none       |variables used to set data number
      integer :: iostat, eof
      logical :: i_exist        !none       |check to determine if file exists
      character (len=80) :: titldum   !           |title of file

      !! input stage: hru_dat.swf and hru_exco.swf (one-line layout)
      allocate (hru_dat(sp_ob%hru))
      call hru_read_dat (in_hru%hru_dat, sp_ob%hru, hru_dat)
      
      allocate (hru_ex(sp_ob%hru))
      call hru_read_exco (in_hru%hru_exco, sp_ob%hru, hru_ex)
            
      !! set hru data to proper input data, then calculation stage:
      !! annual loads (m3=mm*ha*10, t, kg) for routing
      do iob = 1, sp_ob%hru
        ihru = ob(iob)%props
        hru_dat(iob)%obj_no = sp_ob1%hru + ihru - 1
        iwst = ob(hru_dat(iob)%obj_no)%wst
        hru_dat(iob)%precip = cli(iwst)%precip_mm
        hru_dat(iob)%area_ha = ob(hru_dat(iob)%obj_no)%area_ha
        ob(iob)%hd(1:5) = hru_annual_loads (hru_ex(ihru), hru_dat(iob)%precip, hru_dat(iob)%area_ha)
      end do
      
      !! read volume/areas for surface storage (wetland/rice)
      open (107,file = in_hru%hru_wet,recl=1200)
      read (107,*) titldum
      read (107,*) ihru_db
      read (107,*) titldum   !header
      read (107,*) titldum   !units
      
      !! if hru is a wetland/rice, input required data
      do ihru = 1, ihru_db
        read (107,*,iostat=eof) i
        if (eof < 0) exit
        hru_dat(i)%surf_stor = "y"
        backspace (107)
          read (107,*,iostat=eof) k, hru_dat(i)%wet
          if (eof < 0) exit
      end do
      
      close (107)
      
      !! read hru bmp efficiencies
      inquire (file=in_hru%hru_bmp, exist=i_exist)
      if (i_exist .or. in_hru%hru_bmp /= "null") then
        do
          open (107,file = in_hru%hru_bmp,recl=1200)
          read (107,*,iostat=eof) titldum
          if (eof < 0) exit
          read (107,*,iostat=eof) ihru_db
          if (eof < 0) exit
          read (107,*,iostat=eof) titldum   !header
          if (eof < 0) exit
          read (107,*,iostat=eof) titldum   !units
          if (eof < 0) exit
      
          allocate (hru_bmp(sp_ob%hru))
        
          !! if routing over an hru, input required data
          do ihru = 1, ihru_db
            read (107,*,iostat=eof) i
            if (eof < 0) exit
            hru_dat(i)%bmp = "y"
            backspace (107)
            do ipro = 1, 5
              read (107,*,iostat=eof) k, hru_dr(i)%dr(ipro)
              if (eof < 0) exit
            end do
          end do
      
        end do
      end if
      
      close (107)
      
      !! read hru delivery if routing over hru
      inquire (file=in_hru%hru_dr, exist=i_exist)
      if (i_exist .or. in_hru%hru_dr /= "null") then
        do
          open (107,file = in_hru%hru_dr,recl=1200)
          read (107,*,iostat=eof) titldum
          if (eof < 0) exit
          read (107,*,iostat=eof) ihru_db
          if (eof < 0) exit
          read (107,*,iostat=eof) titldum   !header
          if (eof < 0) exit
          read (107,*,iostat=eof) titldum   !units
          if (eof < 0) exit
        
          !! if routing over an hru, input required data
          do ihru = 1, ihru_db
            read (107,*,iostat=eof) i
         if (eof < 0) exit
            hru_dat(i)%dr = "y"
            backspace (107)
            do ipro = 1, 5
              read (107,*,iostat=eof) k, hru_dr(i)%dr(ipro)
              if (eof < 0) exit
            end do
        end do
      
        end do
      end if
      
      close (107)
      
	  return
      end subroutine proc_hru