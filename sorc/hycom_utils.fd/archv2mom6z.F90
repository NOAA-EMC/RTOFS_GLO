program archv2mom6z
  use hycom_io_utils
  use netcdf
  implicit none

  real, parameter :: spval = 2.0**100
  real, parameter :: thref = 1.0e-3
  real, parameter :: g_hycom = 9806.0

  character(len=240) :: varname, archv_a, archv_b, depth_a, grid_a, depths_in, out_nc
  character(len=240) :: arg
  integer            :: narg, i, idx, ios, krec_ssh
  integer            :: smooth, itype
  integer            :: idm, jdm, kdm, nsurf, nlay, iexpt, yrflag, npad, nrecl, kz
  real               :: thbase, sigma(99), time
  real               :: srf_min, srf_max, ssh_min, ssh_max
  logical            :: found_ssh
  real               :: pad(4096)
  real, allocatable    :: depth(:,:), depth_out(:,:), srfhgt(:,:), ssh_m(:,:), ssh_out(:,:), z_levels(:)
  logical, allocatable :: wet_raw(:,:), wet_out(:,:)

  smooth = 0
  itype  = 1
  narg = command_argument_count()
  if (narg < 6) then
    write(6,*) 'Usage: archv2mom6z <var> <archv.a> <depth.a> <grid.a> <depths.in> <out.nc> [--smooth 0|1] [--itype 0..3]'
    call exit(1)
  end if

  call get_command_argument(1, varname)
  call get_command_argument(2, archv_a)
  call get_command_argument(3, depth_a)
  call get_command_argument(4, grid_a)
  call get_command_argument(5, depths_in)
  call get_command_argument(6, out_nc)

  i = 7
  do while (i <= narg)
    call get_command_argument(i, arg)
    select case (trim(arg))
    case ('--smooth')
      if (i + 1 > narg) call exit(1)
      call get_command_argument(i + 1, arg)
      read(arg, *, iostat=ios) smooth
      if (ios /= 0) call exit(1)
      i = i + 2
    case ('--itype')
      if (i + 1 > narg) call exit(1)
      call get_command_argument(i + 1, arg)
      read(arg, *, iostat=ios) itype
      if (ios /= 0) call exit(1)
      i = i + 2
    case default
      write(6,*) 'Error: unknown optional argument: ', trim(arg)
      call exit(1)
    end select
  end do

  call validate_smooth_itype(smooth, itype, strict_exit=.true.)
  call log_smooth_itype_context(varname, smooth, itype)

  if (trim(varname) /= 'ssh') then
    write(6,*) 'Error: v1 currently implements ssh only; got ', trim(varname)
    call exit(1)
  end if

  call read_depths_z_levels(depths_in, kz, z_levels)

  idx = len_trim(archv_a)
  if (idx < 2 .or. archv_a(idx:idx) /= 'a') then
    write(6,*) 'Error: archive path must end in .a: ', trim(archv_a)
    call exit(1)
  end if
  archv_b = archv_a(1:idx - 1) // 'b'
  call read_archv_meta(archv_b, iexpt, yrflag, idm, jdm, kdm, nsurf, nlay, thbase, sigma, time)

  write(6,'(A)') 'Note: bathymetry consistency is verified by check_hycom_archive_bathymetry; skipping duplicate check.'

  npad = 4096 - mod(idm * jdm, 4096)
  if (npad == 4096) npad = 0

  allocate(depth(idm, jdm), depth_out(idm, jdm - 1), srfhgt(idm, jdm), &
           ssh_m(idm, jdm), ssh_out(idm, jdm - 1), &
           wet_raw(idm, jdm), wet_out(idm, jdm - 1), stat=ios)
  if (ios /= 0) then
    write(6,*) 'Error: allocation failed in archv2mom6z'
    call exit(2)
  end if

  if (npad == 0) then
    inquire(iolength=nrecl) depth
  else
    inquire(iolength=nrecl) depth, pad(1:npad)
  end if

  call open_da_file(51, depth_a, 'old', nrecl)
  call read_da_record(depth, idm, jdm, 1, 51, depth_a)
  close(51)

  call find_archv_record(archv_b, 'srfhgt', krec_ssh, found_ssh)
  if (.not. found_ssh) then
    write(6,*) 'Error: srfhgt record not found in ', trim(archv_b)
    call exit(4)
  end if

  call open_da_file(11, archv_a, 'old', nrecl)
  call read_da_record(srfhgt, idm, jdm, krec_ssh, 11, archv_a)
  close(11)

  wet_raw = (depth > 0.0 .and. depth < 0.5 * spval .and. srfhgt < 0.5 * spval)
  if (any(wet_raw)) then
    srf_min = minval(srfhgt, mask=wet_raw)
    srf_max = maxval(srfhgt, mask=wet_raw)
  else
    srf_min = spval
    srf_max = spval
  end if
  write(6,'(A,I0,A,2F14.5)') 'krec_ssh=', krec_ssh, ' raw srfhgt (m*g) min,max = ', srf_min, srf_max

  where (wet_raw)
    ssh_m = srfhgt / (thref * g_hycom)
  elsewhere
    ssh_m = spval
  end where

  call map_h_drop_top_row(depth, depth, idm, jdm, spval, depth_out)
  call map_h_drop_top_row(ssh_m, depth, idm, jdm, spval, ssh_out)

  where (depth_out <= 0.0 .or. depth_out >= 0.5 * spval .or. &
         ssh_out >= 0.5 * spval .or. ssh_out /= ssh_out)
    ssh_out = NF90_FILL_REAL
  end where

  wet_out = (depth_out > 0.0 .and. depth_out < 0.5 * spval .and. &
             ssh_out /= NF90_FILL_REAL .and. ssh_out == ssh_out)
  if (any(wet_out)) then
    ssh_min = minval(ssh_out, mask=wet_out)
    ssh_max = maxval(ssh_out, mask=wet_out)
  else
    ssh_min = NF90_FILL_REAL
    ssh_max = NF90_FILL_REAL
  end if
  write(6,'(A,2F14.5)') 'ssh_out (m, j=2..jdm) min,max = ', ssh_min, ssh_max

  call write_ssh_nc(out_nc, idm, jdm - 1, ssh_out, dble(time), NF90_FILL_REAL)
  write(6,'(A,A)') 'SSH NetCDF written to: ', trim(out_nc)
end program archv2mom6z
