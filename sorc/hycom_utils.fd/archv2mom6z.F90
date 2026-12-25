! Program: archv2mom6z
! Description: Extracts RTOFS/HYCOM archive fields into MOM6-compatible z* NetCDF files.
! Procedure:
!   - Parse CLI arguments (--smooth, --itype, --lowest-temp) and read depths.in / archv.b metadata
!   - Read regional.depth.a and srfhgt, convert SSH to meters, and build z* interfaces/dz
!   - Extract ssh, dz/h, temp/saln (via layer2c + optional floor), or staggered u/v total currents
!   - Truncate northernmost seam row (j = jdm) and write 64bit_offset NetCDF outputs
program archv2mom6z
  use hycom_io_utils
  use netcdf
  implicit none

  real, parameter    :: spval = 2.0**100             ! hycom "fill" value
  real, parameter    :: thref = 1.0e-3               ! m to km
  real, parameter    :: g_hycom = 9806.0             ! g * 1000 m
  integer, parameter :: padding = 4096               ! hycom binary file padding
  real, parameter    :: default_lowest_temp = -2.0   ! default minimum allowed temp (degC)

  character(len=240) :: varname, vnorm, archv_a, archv_b, depth_a, grid_a, depths_in, out_nc ! CLI paths & var names
  character(len=240) :: rec_name, btrop_name, nc_var, nc_units, nc_long, arg               ! record & NetCDF metadata
  character(len=240) :: x_dim_name, y_dim_name                                             ! staggered dim names
  character(len=1)   :: face_tag                                                         ! 'U' or 'V'
  integer            :: narg, i, j, k, l, idx, ios, krec_ssh, krec_btrop, krec_3d          ! indices & record numbers
  integer            :: smooth, itype                                                      ! smoothing & interp flags
  integer            :: idm, jdm, kdm, nsurf, nlay, iexpt, yrflag, npad, nrecl, kz          ! grid & archive dims
  real               :: thbase, sigma(99), time, lowest_temp                               ! archive header & temp floor
  real               :: srf_min, srf_max, ssh_min, ssh_max, dz_min, dz_max, tr_min, tr_max ! wet-cell diagnostics
  logical            :: found_ssh, found_btrop, found_3d, is_tracer, is_vel              ! lookup & branch flags
  real               :: pad(padding)                                                       ! direct-access pad buffer
  integer            :: n_temp_clipped                                                     ! count of clipped wet temp cells
  real, allocatable    :: depth(:,:), depth_out(:,:), srfhgt(:,:), ssh_m(:,:), ssh_out(:,:) ! 2D bathy & SSH
  real, allocatable    :: btrop_2d(:,:)                                                    ! 2D barotropic current
  real, allocatable    :: z_levels(:), z_if(:), dz_3d(:,:,:), dz_out(:,:,:)                ! z* grid & thicknesses
  real, allocatable    :: dp_3d(:,:,:), src_3d(:,:,:), tr_3d(:,:,:), tr_out(:,:,:)        ! 3D HYCOM & remapped fields
  real, allocatable    :: dp_face(:,:,:), dz_face(:,:,:)                                  ! staggered source & target h
  logical, allocatable :: wet_raw(:,:), wet_out(:,:), wet_dz(:,:,:), wet_tr(:,:,:)        ! wet-cell masks
  logical, allocatable :: wet_face(:,:)                                                    ! wet staggered face mask

  smooth      = 0                   ! default for smoothing option
  itype       = 1                   ! default for interpolation
  lowest_temp = default_lowest_temp ! default minimum allowed temp (degC)

  ! Read all positional CLI arguments
  narg = command_argument_count()
  if (narg < 6) then
    write(6,*) 'Usage: archv2mom6z <var> <archv.a> <depth.a> <grid.a> <depths.in> <out.nc> [--smooth 0|1] [--itype 0..3] [--lowest-temp VAL]'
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
    case ('--lowest-temp')
      if (i + 1 > narg) call exit(1)
      call get_command_argument(i + 1, arg)
      read(arg, *, iostat=ios) lowest_temp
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

  ! Normalize alias names (tem->temp, sal->saln) so record lookup and NetCDF naming match
  vnorm = trim(varname)
  if (vnorm == 'tem') vnorm = 'temp'
  if (vnorm == 'sal') vnorm = 'saln'

  is_tracer = (vnorm == 'temp' .or. vnorm == 'saln')
  is_vel    = (vnorm == 'u' .or. vnorm == 'v')
  if (vnorm /= 'ssh' .and. vnorm /= 'dz' .and. vnorm /= 'h' .and. &
      .not. is_tracer .and. .not. is_vel) then
    write(6,*) 'Error: supported vars are ssh, dz, h, temp, saln, u, v; got ', trim(varname)
    call exit(1)
  end if

  ! Read target z* cell centers and HYCOM archive .b metadata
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

  ! Read static bathymetry (record 1 of depth.a)
  call open_da_file(51, depth_a, 'old', nrecl)
  call read_da_record(depth, idm, jdm, 1, 51, depth_a)
  close(51)

  ! SSH is always read because z* layer thicknesses use eta = srfhgt / (thref * g_hycom)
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

  ! Optional 2D smoothing hook (smooth == 1) sits before grid truncation/remapping
  if (smooth == 1 .and. vnorm /= 'ssh') then
    write(6,'(A)') 'Note: smooth=1 requested; 3D pre-remap 2D smoothing hook is a no-op pending mask-aware smoother.'
  end if

  ! Map bathymetry to MOM6 symmetric tripole h-grid (rows 1..jdm-1, matching h2m_p)
  call map_h_drop_top_row(depth, depth, idm, jdm, spval, depth_out)

  if (vnorm == 'ssh') then
    ! Truncate SSH to MOM6 h-grid, mask land for ncview, and write single-variable NetCDF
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
    write(6,'(A,2F14.5)') 'ssh_out (m, j=1..jdm-1) min,max = ', ssh_min, ssh_max

    call write_ssh_nc(out_nc, idm, jdm - 1, ssh_out, dble(time), NF90_FILL_REAL)
    write(6,'(A,A)') 'SSH NetCDF written to: ', trim(out_nc)

  else if (vnorm == 'dz' .or. vnorm == 'h') then
    ! Allocate z* target interfaces and thicknesses on full and truncated h-grids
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

  else if (is_tracer) then
    ! Conservatively remaps temp or saln from HYCOM layers onto z* layers.
    !   - Reconstruct target z* thicknesses dz_3d (coupled to depth + ssh_m)
    !   - Read per-layer HYCOM thknss (dp) and tracer (temp or salin) records
    !   - Convert dp from pressure-thickness (Pa/g-scaled) to meters
    !   - Remap each wet column via layer2c, drop j = jdm, mask land, and apply temp floor
    allocate(z_if(kz + 1), dz_3d(idm, jdm, kz), &
             dp_3d(idm, jdm, kdm), src_3d(idm, jdm, kdm), &
             tr_3d(idm, jdm, kz), tr_out(idm, jdm - 1, kz), &
             wet_tr(idm, jdm - 1, kz), stat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: allocation failed for tracer remapping arrays'
      call exit(2)
    end if

    ! Build identical z* target thicknesses as the dz/h branch so tracer budgets align
    call compute_zstar_interfaces(kz, z_levels, z_if)
    call compute_zstar_dz(idm, jdm, kz, depth, ssh_m, z_if, spval, dz_3d)

    ! Map normalized tracer names to HYCOM .b record labels and MOM6 NetCDF metadata
    if (vnorm == 'temp') then
      rec_name = 'temp'
      nc_var   = 'temp'
      nc_units = 'degC'
      nc_long  = 'Potential temperature remapped to z* layers'
    else
      rec_name = 'salin'
      nc_var   = 'saln'
      nc_units = 'psu'
      nc_long  = 'Salinity remapped to z* layers'
    end if

    ! Read all kdm source layers of thknss and the requested tracer from archv.a
    call open_da_file(11, archv_a, 'old', nrecl)
    do l = 1, kdm
      call find_archv_layer_record(archv_b, 'thknss', l, nlay, krec_3d, found_3d)
      if (.not. found_3d) then
        write(6,'(A,I0)') 'Error: thknss record missing for layer ', l
        call exit(4)
      end if
      call read_da_record(dp_3d(:,:,l), idm, jdm, krec_3d, 11, archv_a)

      call find_archv_layer_record(archv_b, trim(rec_name), l, nlay, krec_3d, found_3d)
      if (.not. found_3d) then
        write(6,'(A,A,A,I0)') 'Error: ', trim(rec_name), ' record missing for layer ', l
        call exit(4)
      end if
      call read_da_record(src_3d(:,:,l), idm, jdm, krec_3d, 11, archv_a)
    end do
    close(11)

    ! Convert HYCOM pressure thickness (m*g) to meters; zero out fill/invalid layers
    where (dp_3d < 0.5 * spval)
      dp_3d = dp_3d / g_hycom
    elsewhere
      dp_3d = 0.0
    end where

    ! Remap each wet column conservatively onto z* layers
    tr_3d = spval
    do j = 1, jdm
      do i = 1, idm
        if (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
            ssh_m(i, j) < 0.5 * spval .and. ssh_m(i, j) == ssh_m(i, j)) then
          call remap_column_layer2c(kdm, dp_3d(i,j,:), src_3d(i,j,:), &
                                      kz, dz_3d(i,j,:), itype, spval, tr_3d(i,j,:))
        end if
      end do
    end do

    ! Truncate top seam row and mask land/non-finite values with NF90_FILL_REAL
    do k = 1, kz
      call map_h_drop_top_row(tr_3d(:,:,k), depth, idm, jdm, spval, tr_out(:,:,k))
      where (depth_out <= 0.0 .or. depth_out >= 0.5 * spval .or. &
             tr_out(:,:,k) >= 0.5 * spval .or. tr_out(:,:,k) /= tr_out(:,:,k))
        tr_out(:,:,k) = NF90_FILL_REAL
      end where
    end do

    ! Log wet-cell min/max bounds for quick sanity checking against .b
    wet_tr = (tr_out /= NF90_FILL_REAL .and. tr_out == tr_out)
    if (any(wet_tr)) then
      tr_min = minval(tr_out, mask=wet_tr)
      tr_max = maxval(tr_out, mask=wet_tr)
    else
      tr_min = NF90_FILL_REAL
      tr_max = NF90_FILL_REAL
    end if
    write(6,'(A,A,A,2F14.5)') trim(nc_var), '_out (j=1..jdm-1, z_l) min,max = ', ' ', tr_min, tr_max

    ! Apply post-remap wet-cell cold-bias floor for potential temperature
    if (vnorm == 'temp') then
      n_temp_clipped = count(wet_tr .and. tr_out < lowest_temp)
      where (wet_tr .and. tr_out < lowest_temp)
        tr_out = lowest_temp
      end where
      if (any(wet_tr)) then
        tr_min = minval(tr_out, mask=wet_tr)
        tr_max = maxval(tr_out, mask=wet_tr)
      end if
      write(6,'(A,F8.3,A,I0,A,2F14.5)') 'temp clipping: floored < ', lowest_temp, &
        ' degC (', n_temp_clipped, ' cells); post-clip min,max = ', tr_min, tr_max
    end if

    call write_tracer_nc(out_nc, trim(nc_var), trim(nc_units), trim(nc_long), &
                         idm, jdm - 1, kz, tr_out, z_levels, dble(time), NF90_FILL_REAL)
    write(6,'(A,A,A)') trim(nc_var), ' NetCDF written to: ', trim(out_nc)

  else
    ! Staggered u/v total-current remapping
    ! Reconstructs total currents on staggered faces and remaps to z* layers.
    !   - Add u_btrop/v_btrop to u-vel./v-vel. (artype=1) while preserving spval/NaN fill
    !   - Average h-grid thknss and z* dz onto staggered U or V faces
    !   - Remap conservatively with layer2c, drop j = jdm, and write (xq, yh) or (xh, yq)
    allocate(z_if(kz + 1), dz_3d(idm, jdm, kz), &
             dp_3d(idm, jdm, kdm), src_3d(idm, jdm, kdm), &
             dp_face(idm, jdm, kdm), dz_face(idm, jdm, kz), &
             btrop_2d(idm, jdm), wet_face(idm, jdm), &
             tr_3d(idm, jdm, kz), tr_out(idm, jdm - 1, kz), &
             wet_tr(idm, jdm - 1, kz), stat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: allocation failed for velocity remapping arrays'
      call exit(2)
    end if

    ! Select staggered grid metadata and HYCOM .b record names for u or v
    if (vnorm == 'u') then
      rec_name   = 'u-vel.'
      btrop_name = 'u_btrop'
      nc_var     = 'u'
      x_dim_name = 'xq'
      y_dim_name = 'yh'
      face_tag   = 'U'
    else
      rec_name   = 'v-vel.'
      btrop_name = 'v_btrop'
      nc_var     = 'v'
      x_dim_name = 'xh'
      y_dim_name = 'yq'
      face_tag   = 'V'
    end if

    ! Compute h-grid z* thicknesses before averaging onto staggered velocity faces
    call compute_zstar_interfaces(kz, z_levels, z_if)
    call compute_zstar_dz(idm, jdm, kz, depth, ssh_m, z_if, spval, dz_3d)

    ! Read 2D barotropic current and per-layer thknss + baroclinic velocity records
    call find_archv_record(archv_b, trim(btrop_name), krec_btrop, found_btrop)
    if (.not. found_btrop) then
      write(6,'(A,A)') 'Error: barotropic record missing: ', trim(btrop_name)
      call exit(4)
    end if

    call open_da_file(11, archv_a, 'old', nrecl)
    call read_da_record(btrop_2d, idm, jdm, krec_btrop, 11, archv_a)

    do l = 1, kdm
      call find_archv_layer_record(archv_b, 'thknss', l, nlay, krec_3d, found_3d)
      if (.not. found_3d) then
        write(6,'(A,I0)') 'Error: thknss record missing for layer ', l
        call exit(4)
      end if
      call read_da_record(dp_3d(:,:,l), idm, jdm, krec_3d, 11, archv_a)

      call find_archv_layer_record(archv_b, trim(rec_name), l, nlay, krec_3d, found_3d)
      if (.not. found_3d) then
        write(6,'(A,A,A,I0)') 'Error: ', trim(rec_name), ' record missing for layer ', l
        call exit(4)
      end if
      call read_da_record(src_3d(:,:,l), idm, jdm, krec_3d, 11, archv_a)

      ! Convert baroclinic to total velocity preserving fill/spval on invalid cells
      where (src_3d(:,:,l) < 0.5 * spval .and. src_3d(:,:,l) == src_3d(:,:,l) .and. &
             btrop_2d < 0.5 * spval .and. btrop_2d == btrop_2d)
        src_3d(:,:,l) = src_3d(:,:,l) + btrop_2d
      elsewhere
        src_3d(:,:,l) = spval
      end where
    end do
    close(11)

    ! Convert HYCOM pressure thickness (m*g) to meters; zero out fill/invalid layers
    where (dp_3d < 0.5 * spval)
      dp_3d = dp_3d / g_hycom
    elsewhere
      dp_3d = 0.0
    end where

    ! Average source dp and target z* dz onto matching staggered faces
    call compute_face_thickness_3d(dp_3d, depth, idm, jdm, kdm, face_tag, spval, dp_face)
    call compute_face_thickness_3d(dz_3d, depth, idm, jdm, kz,  face_tag, spval, dz_face)

    ! Build wet staggered face mask (periodic in x for U, j>1 for V)
    wet_face = .false.
    if (face_tag == 'U') then
      do j = 1, jdm
        do i = 1, idm
          idx = i - 1
          if (idx < 1) idx = idm
          wet_face(i, j) = (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
                            depth(idx, j) > 0.0 .and. depth(idx, j) < 0.5 * spval)
        end do
      end do
    else
      do j = 2, jdm
        do i = 1, idm
          wet_face(i, j) = (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
                            depth(i, j - 1) > 0.0 .and. depth(i, j - 1) < 0.5 * spval)
        end do
      end do
    end if

    ! Remap total velocity columns conservatively onto staggered z* thicknesses
    tr_3d = spval
    do j = 1, jdm
      do i = 1, idm
        if (wet_face(i, j)) then
          where (dp_face(i,j,:) >= 0.5 * spval .or. dp_face(i,j,:) /= dp_face(i,j,:))
            dp_face(i,j,:) = 0.0
          end where
          call remap_column_layer2c(kdm, dp_face(i,j,:), src_3d(i,j,:), &
                                      kz, dz_face(i,j,:), itype, spval, tr_3d(i,j,:))
        end if
      end do
    end do

    ! Map to truncated staggered grid (rows 1..jdm-1) and mask fill/non-finite cells
    do k = 1, kz
      if (face_tag == 'U') then
        call map_u_drop_top_row(tr_3d(:,:,k), depth, idm, jdm, spval, tr_out(:,:,k))
      else
        call map_v_drop_top_row(tr_3d(:,:,k), depth, idm, jdm, spval, tr_out(:,:,k))
      end if
      where (tr_out(:,:,k) >= 0.5 * spval .or. tr_out(:,:,k) /= tr_out(:,:,k))
        tr_out(:,:,k) = NF90_FILL_REAL
      end where
    end do

    wet_tr = (tr_out /= NF90_FILL_REAL .and. tr_out == tr_out)
    if (any(wet_tr)) then
      tr_min = minval(tr_out, mask=wet_tr)
      tr_max = maxval(tr_out, mask=wet_tr)
    else
      tr_min = NF90_FILL_REAL
      tr_max = NF90_FILL_REAL
    end if
    write(6,'(A,A,2F14.5)') trim(nc_var), '_out (j=1..jdm-1, z_l) min,max = ', tr_min, tr_max

    call write_vel_nc(out_nc, trim(nc_var), trim(x_dim_name), trim(y_dim_name), &
                      idm, jdm - 1, kz, tr_out, z_levels, dble(time), NF90_FILL_REAL)
    write(6,'(A,A,A)') trim(nc_var), ' NetCDF written to: ', trim(out_nc)
  end if
end program archv2mom6z
