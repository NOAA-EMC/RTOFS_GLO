program archv2mom6z
  use hycom_io_utils
  use netcdf
  implicit none

  real, parameter    :: spval = 2.0**100   ! hycom "fill" value
  real, parameter    :: thref = 1.0e-3     ! m to km
  real, parameter    :: g_hycom = 9806.0   ! g * 1000 m
  integer, parameter :: padding = 4096     ! hycom binary file padding

  character(len=240) :: varname, archv_a, archv_b, depth_a, grid_a, depths_in, out_nc ! CLI paths/var
  character(len=240) :: arg                                                            ! current CLI token
  integer            :: narg, i, k, idx, ios, krec_ssh                                 ! arg/loop indices & record
  integer            :: smooth, itype                                                  ! smoothing & interp flags
  integer            :: idm, jdm, kdm, nsurf, nlay, iexpt, yrflag, npad, nrecl, kz      ! grid/meta dims
  real               :: thbase, sigma(99), time                                        ! archive header scalars
  real               :: srf_min, srf_max, ssh_min, ssh_max, dz_min, dz_max             ! wet-cell diagnostics
  logical            :: found_ssh                                                      ! record lookup status
  real               :: pad(padding)                                                   ! direct-access pad buffer
  real, allocatable    :: depth(:,:), depth_out(:,:), srfhgt(:,:), ssh_m(:,:), ssh_out(:,:) ! 2D bathy/SSH
  real, allocatable    :: z_levels(:), z_if(:), dz_3d(:,:,:), dz_out(:,:,:)            ! z* grid & thicknesses
  logical, allocatable :: wet_raw(:,:), wet_out(:,:), wet_dz(:,:,:)                    ! wet-cell masks

  smooth = 0  ! default for smoothing option
  itype  = 1  ! default for interpolation

  ! Read all positional and optional CLI arguments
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

  ! Parse optional flags after positional arguments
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

  ! Validate and log smooth/itype context and supported variable names
  call validate_smooth_itype(smooth, itype, strict_exit=.true.)
  call log_smooth_itype_context(varname, smooth, itype)

  if (trim(varname) /= 'ssh' .and. trim(varname) /= 'dz' .and. trim(varname) /= 'h') then
    write(6,*) 'Error: supported vars are ssh, dz, h; got ', trim(varname)
    call exit(1)
  end if

  ! Read target depths (cell center values) and archive metadata
  call read_depths_z_levels(depths_in, kz, z_levels)

  idx = len_trim(archv_a)
  if (idx < 2 .or. archv_a(idx:idx) /= 'a') then
    write(6,*) 'Error: archive path must end in .a: ', trim(archv_a)
    call exit(1)
  end if
  archv_b = archv_a(1:idx - 1) // 'b'
  call read_archv_meta(archv_b, iexpt, yrflag, idm, jdm, kdm, nsurf, nlay, thbase, sigma, time)

  ! Point to dedicated bathymetry diagnostic to avoid redundant full-archive checks
  write(6,'(A)') 'Note: bathymetry consistency is verified by check_hycom_archive_bathymetry; skipping duplicate check.'

  ! Compute direct-access record length with 4096-word HYCOM padding
  npad = padding - mod(idm * jdm, padding)
  if (npad == padding) npad = 0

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

  ! Read static bathymetry
  call open_da_file(51, depth_a, 'old', nrecl)
  call read_da_record(depth, idm, jdm, 1, 51, depth_a)
  close(51)

  ! SSH is always read because it is used to define z* levels
  call find_archv_record(archv_b, 'srfhgt', krec_ssh, found_ssh)
  if (.not. found_ssh) then
    write(6,*) 'Error: srfhgt record not found in ', trim(archv_b)
    call exit(4)
  end if

  call open_da_file(11, archv_a, 'old', nrecl)
  call read_da_record(srfhgt, idm, jdm, krec_ssh, 11, archv_a)
  close(11)

  ! Report raw srfhgt bounds on wet cells to compare directly against .b
  wet_raw = (depth > 0.0 .and. depth < 0.5 * spval .and. srfhgt < 0.5 * spval)
  if (any(wet_raw)) then
    srf_min = minval(srfhgt, mask=wet_raw)
    srf_max = maxval(srfhgt, mask=wet_raw)
  else
    srf_min = spval
    srf_max = spval
  end if
  write(6,'(A,I0,A,2F14.5)') 'krec_ssh=', krec_ssh, ' raw srfhgt (m*g) min,max = ', srf_min, srf_max

  ! Convert HYCOM srfhgt (m*g) to SSH in meters on wet cells
  where (wet_raw)
    ssh_m = srfhgt / (thref * g_hycom)
  elsewhere
    ssh_m = spval
  end where

  ! Map bathymetry to MOM6 symmetric tripole h-grid (rows 1..jdm-1, matching h2m_p)
  call map_h_drop_top_row(depth, depth, idm, jdm, spval, depth_out)

  if (trim(varname) == 'ssh') then
    call map_h_drop_top_row(ssh_m, depth, idm, jdm, spval, ssh_out)

    ! Mask land and non-finite cells using NetCDF float fill value for ncview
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
    write(6,'(A,2F14.5)') 'ssh_out (m, j=1..jdm-1) min,max = ', ssh_min, ssh_max

    call write_ssh_nc(out_nc, idm, jdm - 1, ssh_out, dble(time), NF90_FILL_REAL)
    write(6,'(A,A)') 'SSH NetCDF written to: ', trim(out_nc)
  else
    ! Compute SSH-coupled z* interfaces and partial-bottom-step layer thicknesses
    allocate(z_if(kz + 1), dz_3d(idm, jdm, kz), dz_out(idm, jdm - 1, kz), &
             wet_dz(idm, jdm - 1, kz), stat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: allocation failed for z* dz arrays'
      call exit(2)
    end if

    call compute_zstar_interfaces(kz, z_levels, z_if)
    call compute_zstar_dz(idm, jdm, kz, depth, ssh_m, z_if, spval, dz_3d)

    do k = 1, kz
      call map_h_drop_top_row(dz_3d(:,:,k), depth, idm, jdm, spval, dz_out(:,:,k))
      where (depth_out <= 0.0 .or. depth_out >= 0.5 * spval .or. &
             dz_out(:,:,k) >= 0.5 * spval .or. dz_out(:,:,k) /= dz_out(:,:,k))
        dz_out(:,:,k) = NF90_FILL_REAL
      end where
    end do

    wet_dz = (dz_out /= NF90_FILL_REAL .and. dz_out == dz_out)
    if (any(wet_dz)) then
      dz_min = minval(dz_out, mask=wet_dz)
      dz_max = maxval(dz_out, mask=wet_dz)
    else
      dz_min = NF90_FILL_REAL
      dz_max = NF90_FILL_REAL
    end if
    write(6,'(A,2F14.5)') 'dz_out (m, j=1..jdm-1, z_l) min,max = ', dz_min, dz_max

    call write_dz_nc(out_nc, idm, jdm - 1, kz, dz_out, z_levels, dble(time), NF90_FILL_REAL)
    write(6,'(A,A)') 'z* dz NetCDF written to: ', trim(out_nc)
  end if
end program archv2mom6z
