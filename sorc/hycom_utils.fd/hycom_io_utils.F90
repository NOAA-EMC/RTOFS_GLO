! ==============================================================================
! Module: hycom_io_utils
! Description: Utility routines for reading/writing HYCOM (archive/depth) files:
!              .b metadata and record lookup, direct-access .a I/O, MOM6 grid
!              mapping, smooth/itype validation, z* thicknesses, and NetCDF I/O.
! ==============================================================================

module hycom_io_utils
  use netcdf
  implicit none
  private
  public :: read_archv_meta, read_da_record, open_da_file, &
            write_da_record, write_depth_b, write_anom_nc, &
            find_archv_record, read_depths_z_levels, &
            map_h_drop_top_row, write_ssh_nc, &
            validate_smooth_itype, log_smooth_itype_context, &
            compute_zstar_interfaces, compute_zstar_dz, write_dz_nc, &
            remap_column_layer2c, write_tracer_nc, find_archv_layer_record, &
            map_u_drop_top_row, map_v_drop_top_row, compute_face_thickness_3d, &
            write_vel_nc

contains

  ! ----------------------------------------------------------------------------
  ! Subroutine: validate_smooth_itype
  ! Description: Validates CLI/config values for smooth and itype and emits
  !              actionable messages matching HYCOM conventions.
  ! Procedure:
  !   - Check smooth in {0, 1} (0=F, 1=T) and itype in {0..3}
  !   - Abort on invalid values when strict_exit=.true., else default & warn
  !   - Log validated configuration when inputs are already valid
  ! ----------------------------------------------------------------------------
  subroutine validate_smooth_itype(smooth, itype, strict_exit)
    integer, intent(inout)        :: smooth, itype ! smoothing & interp flags
    logical, intent(in), optional :: strict_exit ! abort on invalid flags

    logical :: do_exit     ! resolved strict-exit behavior
    integer :: orig_smooth ! incoming smooth value
    integer :: orig_itype  ! incoming itype value

    do_exit = .true.
    if (present(strict_exit)) do_exit = strict_exit

    orig_smooth = smooth
    orig_itype  = itype

    if (smooth /= 0 .and. smooth /= 1) then
      write(6,'(A,I0,A)') 'Warning: invalid smooth=', smooth, &
        ' (expected 0=F [no smoothing] or 1=T [smooth layered fields]).'
      if (do_exit) then
        write(6,'(A)') 'Error: aborting due to invalid smooth option.'
        call exit(1)
      else
        smooth = 0
        write(6,'(A,I0)') 'Info: defaulting smooth to ', smooth
      end if
    end if

    if (itype < 0 .or. itype > 3) then
      write(6,'(A,I0,A)') 'Warning: invalid itype=', itype, &
        ' (expected 0=sample, 1=linear, 2=parabolic, 3=cubic).'
      if (do_exit) then
        write(6,'(A)') 'Error: aborting due to invalid itype option.'
        call exit(1)
      else
        itype = 1
        write(6,'(A,I0)') 'Info: defaulting itype to ', itype
      end if
    end if

    if (smooth == orig_smooth .and. itype == orig_itype) then
      write(6,'(A,I0,A,I0)') 'Config validated: smooth=', smooth, ', itype=', itype
    end if
  end subroutine validate_smooth_itype

  ! ----------------------------------------------------------------------------
  ! Subroutine: log_smooth_itype_context
  ! Description: Prints context-aware guidance on how smooth and itype apply
  !              to 2D ssh, 3D z* dz/h, and other requested variables.
  ! Procedure:
  !   - Format human-readable descriptions for smooth and itype
  !   - Emit variable-specific applicability notes to stdout
  ! ----------------------------------------------------------------------------
  subroutine log_smooth_itype_context(varname, smooth, itype)
    character(len=*), intent(in) :: varname ! requested variable name
    integer,          intent(in) :: smooth  ! smoothing flag (0=F, 1=T)
    integer,          intent(in) :: itype   ! interpolation type (0..3)

    character(len=32) :: vname       ! trimmed variable name
    character(len=32) :: smooth_desc ! text summary of smooth
    character(len=32) :: itype_desc  ! text summary of itype

    vname = adjustl(varname)

    select case (smooth)
    case (0)
      smooth_desc = '0=F (no 2D smoothing)'
    case (1)
      smooth_desc = '1=T (smooth layered fields)'
    case default
      smooth_desc = 'unknown'
    end select

    select case (itype)
    case (0)
      itype_desc = '0=sample (layer containing z)'
    case (1)
      itype_desc = '1=linear (between centers / PLM)'
    case (2)
      itype_desc = '2=parabolic (PPM)'
    case (3)
      itype_desc = '3=cubic (PCHIP)'
    case default
      itype_desc = 'unknown'
    end select

    if (trim(vname) == 'ssh' .or. trim(vname) == 'srfhgt') then
      write(6,'(A)') 'Info [smooth]: 2D surface height (ssh) is not smoothed; ' // &
        'smooth applies only to 3D layered fields (0=F, 1=T).'
      if (smooth /= 0) then
        write(6,'(A)') 'Info [smooth]: ignoring non-zero smooth flag for ssh.'
      end if
      write(6,'(A)') 'Info [itype]: vertical interpolation (' // trim(itype_desc) // &
        ') is not used for 2D ssh.'
    else if (trim(vname) == 'dz' .or. trim(vname) == 'h') then
      write(6,'(A)') 'Info [smooth]: ' // trim(smooth_desc) // &
        ' (note: smoothing dp before deriving interfaces can alter column totals).'
      write(6,'(A)') 'Info [itype]: ' // trim(itype_desc) // &
        ' (verify conservative z* thickness handling for dz/h).'
    else
      write(6,'(A)') 'Info [smooth]: ' // trim(smooth_desc) // ' for variable ' // trim(vname)
      write(6,'(A)') 'Info [itype]: ' // trim(itype_desc) // ' for variable ' // trim(vname)
    end if
  end subroutine log_smooth_itype_context

  ! ----------------------------------------------------------------------------
  ! Subroutine: open_da_file
  ! Description: Opens a direct-access unformatted HYCOM binary file.
  ! Procedure:
  !   - Open with explicit record length recl=file_recl
  !   - Report diagnostics and exit(3) on failure
  ! ----------------------------------------------------------------------------
  subroutine open_da_file(iunit, filename, file_status, file_recl)
    integer, intent(in)          :: iunit       ! Fortran unit number
    character(len=*), intent(in) :: filename    ! path to .a file
    character(len=*), intent(in) :: file_status ! 'old' or 'replace'
    integer, intent(in)          :: file_recl   ! direct-access record length

    integer :: ios ! open status code

    open(unit=iunit, file=filename, form='unformatted', status=file_status, &
         access='direct', recl=file_recl, iostat=ios)

    if (ios /= 0) then
      write(6,*) 'Error: cannot open ', trim(filename)
      write(6,*) 'ios   = ', ios
      write(6,*) 'nrecl = ', file_recl
      call exit(3)
    end if
  end subroutine open_da_file

  ! ----------------------------------------------------------------------------
  ! Subroutine: read_da_record
  ! Description: Reads one 2D direct-access record from an open .a unit.
  ! Procedure:
  !   - Read record krec into array a(idm, jdm)
  !   - Abort with exit(4) if the read fails
  ! ----------------------------------------------------------------------------
  subroutine read_da_record(a, idm, jdm, krec, iunit, filename)
    integer, intent(in)          :: idm, jdm  ! horizontal array dimensions
    integer, intent(in)          :: krec      ! 1-based record index
    integer, intent(in)          :: iunit     ! open Fortran unit
    real, intent(out)            :: a(idm, jdm) ! output 2D field
    character(len=*), intent(in) :: filename  ! source path for error logs

    integer :: ios ! read status code

    read(iunit, rec=krec, iostat=ios) a
    if (ios /= 0) then
      write(6,*) 'Error: cannot read record ', krec, ' from file ', trim(filename)
      call exit(4)
    end if
  end subroutine read_da_record

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_da_record
  ! Description: Writes one 2D direct-access record with optional HYCOM padding.
  ! Procedure:
  !   - Write a directly if npad == 0, else append pad(1:npad) filled with spval
  !   - Abort with exit(4) on write error
  ! ----------------------------------------------------------------------------
  subroutine write_da_record(a, idm, jdm, krec, iunit, npad, spval)
    integer, intent(in) :: idm, jdm ! horizontal array dimensions
    integer, intent(in) :: krec     ! 1-based record index
    integer, intent(in) :: iunit    ! open Fortran unit
    integer, intent(in) :: npad     ! trailing padding words
    real, intent(in)    :: a(idm, jdm) ! 2D array to write
    real, intent(in)    :: spval    ! HYCOM fill value for padding

    real    :: pad(4096) ! scratch padding buffer
    integer :: ios       ! write status code

    if (npad == 0) then
      write(iunit, rec=krec, iostat=ios) a
    else
      pad(1:npad) = spval
      write(iunit, rec=krec, iostat=ios) a, pad(1:npad)
    end if

    if (ios /= 0) then
      write(6,*) 'Error: cannot write record ', krec, ' ios=', ios
      call exit(4)
    end if
  end subroutine write_da_record

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_depth_b
  ! Description: Clones a bathymetry .b header and updates min/max depth line.
  ! Procedure:
  !   - Copy first 5 header lines from orig_b to corr_b
  !   - Append updated min,max depth summary line and close units
  ! ----------------------------------------------------------------------------
  subroutine write_depth_b(orig_b, corr_b, dmin, dmax)
    character(len=*), intent(in) :: orig_b, corr_b ! input/output .b paths
    real, intent(in)             :: dmin, dmax       ! corrected depth extrema

    integer            :: ios, k, u_orig, u_corr ! status, loop index & units
    character(len=240) :: cline                  ! scratch header line

    open(newunit=u_orig, file=orig_b, form='formatted', status='old', iostat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: cannot open ', trim(orig_b)
      call exit(3)
    end if

    open(newunit=u_corr, file=corr_b, form='formatted', status='replace', iostat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: cannot open ', trim(corr_b)
      close(u_orig)
      call exit(3)
    end if

    do k = 1, 5
      read(u_orig, '(a)') cline
      write(u_corr, '(a)') trim(cline)
    end do
    write(u_corr, '(a,2f12.5)') 'min,max depth = ', dmin, dmax

    close(u_orig)
    close(u_corr)
  end subroutine write_depth_b

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_anom_nc
  ! Description: Writes bathymetry anomaly diagnostics to a 64-bit NetCDF file.
  ! Procedure:
  !   - Define nx, ny dimensions and depth_anom, depth_orig, depth_corr variables
  !   - Attach _FillValue, units, and long_name metadata
  !   - Write arrays and close file
  ! ----------------------------------------------------------------------------
  subroutine write_anom_nc(nc_filename, idm, jdm, anom, depth_orig, depth_corr, spval)
    character(len=*), intent(in) :: nc_filename                    ! output .nc path
    integer, intent(in)          :: idm, jdm                       ! grid dimensions
    real, intent(in)             :: anom(idm, jdm)                 ! depth anomaly (m)
    real, intent(in)             :: depth_orig(idm, jdm)           ! original depth (m)
    real, intent(in)             :: depth_corr(idm, jdm)           ! corrected depth (m)
    real, intent(in)             :: spval                          ! NetCDF fill value

    integer :: ncid, dimids(2), nx_dimid, ny_dimid ! NetCDF IDs
    integer :: varid_anom, varid_orig, varid_corr   ! variable IDs

    call check_nc(nf90_create(trim(nc_filename), ior(nf90_clobber, nf90_64bit_offset), ncid))

    call check_nc(nf90_def_dim(ncid, 'nx', idm, nx_dimid))
    call check_nc(nf90_def_dim(ncid, 'ny', jdm, ny_dimid))
    dimids = (/ nx_dimid, ny_dimid /)

    call check_nc(nf90_def_var(ncid, 'depth_anom', nf90_float, dimids, varid_anom))
    call check_nc(nf90_put_att(ncid, varid_anom, '_FillValue', spval))
    call check_nc(nf90_put_att(ncid, varid_anom, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_anom, 'long_name', 'static_depth minus archive_summed_depth'))

    call check_nc(nf90_def_var(ncid, 'depth_orig', nf90_float, dimids, varid_orig))
    call check_nc(nf90_put_att(ncid, varid_orig, '_FillValue', spval))
    call check_nc(nf90_put_att(ncid, varid_orig, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_orig, 'long_name', 'original static bathymetry'))

    call check_nc(nf90_def_var(ncid, 'depth_corr', nf90_float, dimids, varid_corr))
    call check_nc(nf90_put_att(ncid, varid_corr, '_FillValue', spval))
    call check_nc(nf90_put_att(ncid, varid_corr, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_corr, 'long_name', 'corrected bathymetry (depth_orig - depth_anom)'))

    call check_nc(nf90_enddef(ncid))

    call check_nc(nf90_put_var(ncid, varid_anom, anom))
    call check_nc(nf90_put_var(ncid, varid_orig, depth_orig))
    call check_nc(nf90_put_var(ncid, varid_corr, depth_corr))

    call check_nc(nf90_close(ncid))
  end subroutine write_anom_nc

  ! ----------------------------------------------------------------------------
  ! Subroutine: check_nc
  ! Description: Checks NetCDF return status and aborts with message on error.
  ! Procedure:
  !   - Compare status against nf90_noerr and print strerror if non-zero
  ! ----------------------------------------------------------------------------
  subroutine check_nc(status)
    integer, intent(in) :: status ! NetCDF API return code

    if (status /= nf90_noerr) then
      write(6,*) 'NetCDF Error: ', trim(nf90_strerror(status))
      call exit(5)
    end if
  end subroutine check_nc

  ! ----------------------------------------------------------------------------
  ! Subroutine: read_archv_meta
  ! Description: Parses HYCOM archive .b metadata for grid and layer counts.
  ! Procedure:
  !   - Read header and iexpt/yrflag/idm/jdm records
  !   - Infer nsurf, nlay, and kdm from thknss record spacing
  ! ----------------------------------------------------------------------------
  subroutine read_archv_meta(filename_b, iexpt, yrflag, idm, jdm, kdm, nsurf, nlay, thbase, sigma, time)
    character(len=*), intent(in)  :: filename_b         ! archive .b path
    integer, intent(out)          :: iexpt, yrflag      ! experiment & calendar flags
    integer, intent(out)          :: idm, jdm, kdm      ! horizontal & vertical sizes
    integer, intent(out)          :: nsurf, nlay        ! surface & per-layer record counts
    real, intent(out)             :: thbase, sigma(99)  ! reference & sigma arrays
    real, intent(out)             :: time               ! model time scalar

    integer            :: ios, k, l, unit_b ! status, loop counters & file unit
    character(len=6)   :: cvarin            ! expected header keyword
    character(len=240) :: cline             ! scratch .b line

    thbase = 0.0
    sigma  = 0.0
    time   = 0.0

    open(newunit=unit_b, file=filename_b, form='formatted', status='old', iostat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: cannot open ', trim(filename_b)
      write(6,*) 'ios   = ', ios
      call exit(3)
    end if

    read(unit_b,*)
    read(unit_b,*)
    read(unit_b,*)
    read(unit_b,*)
    read(unit_b,*)

    read(unit_b,*) iexpt, cvarin
    if (cvarin /= 'iexpt ') then
      write(6,*) 'Error in hycom_profile: bad .b file'
      write(6,*) 'filename: ', trim(filename_b)
      call exit(4)
    end if

    read(unit_b,*) yrflag
    read(unit_b,*) idm
    read(unit_b,*) jdm

    read(unit_b,'(a)') cline
    do l = 1, 99
      read(unit_b,'(a)', iostat=ios) cline
      if (ios /= 0) then
        exit
      else if (cline(1:8) == 'thknss  ') then
        exit
      end if
    end do
    nsurf = l - 1

    do l = 2, 99
      read(unit_b,'(a)', iostat=ios) cline
      if (ios /= 0) then
        exit
      else if (cline(1:8) == 'thknss  ') then
        exit
      end if
    end do
    nlay = l - 1

    rewind(unit=unit_b)
    do k = 1, nsurf + 10
      read(unit_b,'(a)') cline
    end do

    do k = 1, 999
      read(unit_b,'(a)', iostat=ios) cline
      if (ios /= 0) exit
      if (cline(1:8) /= 'thknss  ') exit

      do l = 2, nlay
        read(unit_b,'(a)', iostat=ios) cline
        if (ios /= 0) exit
      end do
    end do
    kdm = k - 1

    close(unit_b)

    write(6,*)
    write(6,*) 'Finished read: ', trim(filename_b)
    write(6,*) 'Dimensions: '
    write(6,*) 'nx: ', idm, 'ny: ', jdm, 'nz: ', kdm
    write(6,*)
  end subroutine read_archv_meta

  ! ----------------------------------------------------------------------------
  ! Subroutine: find_archv_record
  ! Description: Finds the 1-based direct-access record index in archv.a for
  !              a field using the companion .b file.
  ! Procedure:
  !   - Skip header lines until the 'field ... time step' table header
  !   - Count data records with '=' and match trimmed field_name
  ! ----------------------------------------------------------------------------
  subroutine find_archv_record(filename_b, field_name, krec_out, found)
    character(len=*), intent(in)  :: filename_b ! archive .b path
    character(len=*), intent(in)  :: field_name ! target 8-char record name
    integer,          intent(out) :: krec_out   ! 1-based record number
    logical,          intent(out) :: found      ! true if record matched

    integer            :: unit_b, ios, irec, eq_pos ! unit, status, counter & '=' index
    character(len=240) :: cline                     ! scratch .b line
    character(len=8)   :: target_name, rec_name     ! normalized field names
    logical            :: in_records                ! true once data table begins

    found = .false.
    krec_out = 0
    target_name = adjustl(field_name)

    open(newunit=unit_b, file=filename_b, form='formatted', status='old', iostat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: cannot open ', trim(filename_b)
      call exit(3)
    end if

    in_records = .false.
    irec = 0
    do
      read(unit_b, '(a)', iostat=ios) cline
      if (ios /= 0) exit
      if (.not. in_records) then
        if (index(cline, 'field') == 1 .and. index(cline, 'time step') > 0) then
          in_records = .true.
        end if
        cycle
      end if
      eq_pos = index(cline, '=')
      if (eq_pos > 1) then
        rec_name = adjustl(cline(1:min(8, eq_pos - 1)))
        irec = irec + 1
        if (rec_name == target_name) then
          krec_out = irec
          found = .true.
          exit
        end if
      end if
    end do

    close(unit_b)
  end subroutine find_archv_record

  ! ----------------------------------------------------------------------------
  ! Subroutine: read_depths_z_levels
  ! Description: Reads kz and target z cell-center levels from depths_in.
  ! Procedure:
  !   - Skip blank lines and any legacy 'smooth' or 'itype' entries
  !   - Parse kz from the 'kz' line, then allocate and read kz depth values
  ! ----------------------------------------------------------------------------
  subroutine read_depths_z_levels(filename, kz, z_levels)
    character(len=*), intent(in)   :: filename    ! target depths config path
    integer,          intent(out)  :: kz          ! number of target z levels
    real, allocatable, intent(out) :: z_levels(:) ! cell-center depths (m)

    integer            :: unit_z, ios, k, idx ! unit, status & loop indices
    character(len=240) :: cline               ! scratch config line
    real               :: zval                ! parsed depth value

    kz = 0
    open(newunit=unit_z, file=filename, form='formatted', status='old', iostat=ios)
    if (ios /= 0) then
      write(6,*) 'Error: cannot open ', trim(filename)
      call exit(3)
    end if

    do
      read(unit_z, '(a)', iostat=ios) cline
      if (ios /= 0) exit
      if (len_trim(cline) == 0) cycle
      if (index(cline, "'smooth'") > 0 .or. index(cline, "'itype") > 0) cycle
      if (index(cline, "'kz") > 0) then
        read(cline, *, iostat=ios) kz
        if (ios /= 0 .or. kz <= 0) then
          write(6,*) 'Error: invalid kz in ', trim(filename)
          call exit(4)
        end if
        allocate(z_levels(kz))
        idx = 0
        do k = 1, kz
          read(unit_z, '(a)', iostat=ios) cline
          if (ios /= 0) then
            write(6,*) 'Error: unexpected EOF reading z levels in ', trim(filename)
            call exit(4)
          end if
          if (index(cline, "'smooth'") > 0 .or. index(cline, "'itype") > 0) cycle
          read(cline, *, iostat=ios) zval
          if (ios /= 0) then
            write(6,*) 'Error: failed to parse z level in ', trim(filename)
            call exit(4)
          end if
          idx = idx + 1
          if (idx <= kz) z_levels(idx) = zval
        end do
        exit
      end if
    end do

    close(unit_z)
    if (.not. allocated(z_levels) .or. kz <= 0) then
      write(6,*) 'Error: kz / z levels not found in ', trim(filename)
      call exit(4)
    end if
  end subroutine read_depths_z_levels

  ! ----------------------------------------------------------------------------
  ! Subroutine: map_h_drop_top_row
  ! Description: Maps HYCOM h-grid (idm, jdm) to MOM6 symmetric tripole h-grid
  !              (idm, jdm-1), matching h2m_p (mto = jdm - 1) by keeping rows
  !              1..jdm-1 and dropping the northernmost seam row j = jdm.
  ! Procedure:
  !   - Loop j = 1, jdm - 1 and i = 1, idm
  !   - Copy valid wet cells, else write spval
  ! ----------------------------------------------------------------------------
  subroutine map_h_drop_top_row(fld_in, depth_in, idm, jdm, spval, fld_out)
    integer, intent(in)  :: idm, jdm                 ! HYCOM grid dimensions
    real,    intent(in)  :: fld_in(idm, jdm)         ! input HYCOM h-grid field
    real,    intent(in)  :: depth_in(idm, jdm)       ! static bathymetry (m)
    real,    intent(in)  :: spval                    ! HYCOM missing/fill value
    real,    intent(out) :: fld_out(idm, jdm - 1)    ! output MOM6 h-grid field

    integer :: i, j ! grid indices

    do j = 1, jdm - 1
      do i = 1, idm
        if (depth_in(i, j) > 0.0 .and. depth_in(i, j) < 0.5 * spval .and. &
            fld_in(i, j) < 0.5 * spval) then
          fld_out(i, j) = fld_in(i, j)
        else
          fld_out(i, j) = spval
        end if
      end do
    end do
  end subroutine map_h_drop_top_row

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_ssh_nc
  ! Description: Writes 64-bit offset single-variable SSH NetCDF with NF90_FILL,
  !              _FillValue, and missing_value on (xh, yh, Time).
  ! Procedure:
  !   - Create 64-bit offset file with NF90_NOFILL create flag and define dims
  !   - Define Time and ssh with explicit fill metadata
  !   - Write time scalar and 2D slab in a single call, then close
  ! ----------------------------------------------------------------------------
  subroutine write_ssh_nc(nc_filename, nx, ny, ssh_out, time_days, fill_val)
    character(len=*), intent(in) :: nc_filename      ! output NetCDF path
    integer,          intent(in) :: nx, ny           ! output grid dimensions
    real,             intent(in) :: ssh_out(nx, ny)  ! sea surface height (m)
    real,             intent(in) :: fill_val         ! NetCDF fill/missing value
    double precision, intent(in) :: time_days        ! archive timestamp (days)

    integer          :: ncid, dimids(3), xh_dimid, yh_dimid, time_dimid ! NetCDF IDs
    integer          :: varid_ssh, varid_time                           ! variable IDs
    integer          :: start3(3), count3(3)                            ! hyperslab bounds
    double precision :: tvec(1)                                         ! time record buffer

    call check_nc(nf90_create(trim(nc_filename), &
                  ior(nf90_clobber, ior(nf90_64bit_offset, nf90_nofill)), ncid))

    call check_nc(nf90_def_dim(ncid, 'xh', nx, xh_dimid))
    call check_nc(nf90_def_dim(ncid, 'yh', ny, yh_dimid))
    call check_nc(nf90_def_dim(ncid, 'Time', NF90_UNLIMITED, time_dimid))

    call check_nc(nf90_def_var(ncid, 'Time', NF90_DOUBLE, (/ time_dimid /), varid_time))
    call check_nc(nf90_put_att(ncid, varid_time, 'units', 'days'))
    call check_nc(nf90_put_att(ncid, varid_time, 'cartesian_axis', 'T'))

    dimids = (/ xh_dimid, yh_dimid, time_dimid /)
    call check_nc(nf90_def_var(ncid, 'ssh', NF90_FLOAT, dimids, varid_ssh))
    call check_nc(nf90_def_var_fill(ncid, varid_ssh, NF90_FILL, fill_val))
    call check_nc(nf90_put_att(ncid, varid_ssh, '_FillValue', fill_val))
    call check_nc(nf90_put_att(ncid, varid_ssh, 'missing_value', fill_val))
    call check_nc(nf90_put_att(ncid, varid_ssh, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_ssh, 'long_name', 'Sea surface height'))

    call check_nc(nf90_enddef(ncid))

    tvec(1) = time_days
    call check_nc(nf90_put_var(ncid, varid_time, tvec, start=(/ 1 /), count=(/ 1 /)))

    start3 = (/ 1, 1, 1 /)
    count3 = (/ nx, ny, 1 /)
    call check_nc(nf90_put_var(ncid, varid_ssh, ssh_out, start=start3, count=count3))

    call check_nc(nf90_close(ncid))
  end subroutine write_ssh_nc

  ! ----------------------------------------------------------------------------
  ! Subroutine: compute_zstar_interfaces
  ! Description: Builds kz+1 interface depths from kz cell-center z_levels.
  ! Procedure:
  !   - Anchor surface interface at z_if(1) = 0.0
  !   - Interpolate interior interfaces as midpoints between adjacent centers
  !   - Extrapolate bottom interface using the deepest cell spacing (with guard)
  ! ----------------------------------------------------------------------------
  subroutine compute_zstar_interfaces(kz, z_levels, z_if)
    integer, intent(in)  :: kz           ! number of target z levels
    real,    intent(in)  :: z_levels(kz) ! cell-center depths (m, positive down)
    real,    intent(out) :: z_if(kz + 1) ! interface depths (m, kz+1)

    integer :: k      ! vertical index
    real    :: dz_bot ! bottom-cell thickness estimate (m)

    z_if(1) = 0.0
    do k = 1, kz - 1
      z_if(k + 1) = 0.5 * (z_levels(k) + z_levels(k + 1))
    end do
    if (kz == 1) then
      dz_bot = max(2.0 * z_levels(1), 1.0)
    else
      dz_bot = max(z_levels(kz) - z_levels(kz - 1), 0.1)
    end if
    z_if(kz + 1) = max(z_levels(kz) + 0.5 * dz_bot, z_if(kz))

  end subroutine compute_zstar_interfaces

  ! ----------------------------------------------------------------------------
  ! Subroutine: compute_zstar_dz
  ! Description: Computes SSH-coupled z* layer thicknesses dz(idm, jdm, kz)
  !              with partial bottom steps so wet columns sum to depth + eta.
  ! Procedure:
  !   - Initialize all cells to spval
  !   - For wet columns with valid eta_m, compute h_eff = depth + eta_m and
  !     stretch factor s_star = h_eff / depth
  !   - Clip stretched interfaces at h_eff so bottom layers take partial steps
  ! ----------------------------------------------------------------------------
  subroutine compute_zstar_dz(idm, jdm, kz, depth, eta_m, z_if, spval, dz)
    integer, intent(in)  :: idm, jdm, kz     ! horizontal & vertical dims
    real,    intent(in)  :: depth(idm, jdm)  ! static bathymetry (m)
    real,    intent(in)  :: eta_m(idm, jdm)  ! sea surface height (m)
    real,    intent(in)  :: z_if(kz + 1)     ! nominal interface depths (m)
    real,    intent(in)  :: spval            ! HYCOM missing/fill value
    real,    intent(out) :: dz(idm, jdm, kz) ! z* layer thicknesses (m)

    integer :: i, j, k                    ! grid indices
    real    :: h_eff, s_star, z_top, z_bot ! stretched column height, ratio & bounds

    dz = spval
    do j = 1, jdm
      do i = 1, idm
        if (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
            eta_m(i, j) < 0.5 * spval .and. eta_m(i, j) == eta_m(i, j)) then
          h_eff = depth(i, j) + eta_m(i, j)
          if (h_eff <= 0.0) h_eff = min(depth(i, j), 0.01)
          s_star = h_eff / depth(i, j)

!         do k = 1, kz
!           z_top = min(z_if(k)     * s_star, h_eff)
!           z_bot = min(z_if(k + 1) * s_star, h_eff)
!           dz(i, j, k) = max(0.0, z_bot - z_top)
!         end do

          do k = 1, kz
            z_top = min(z_if(k) * s_star, h_eff)
            if (k == kz) then
              z_bot = h_eff
            else
              z_bot = min(z_if(k + 1) * s_star, h_eff)
            end if
            dz(i, j, k) = max(0.0, z_bot - z_top)
          end do
        end if
      end do
    end do
  end subroutine compute_zstar_dz

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_dz_nc
  ! Description: Writes 64-bit offset 3D z* thickness NetCDF (xh, yh, z_l, Time)
  !              with NF90_FILL, _FillValue, and missing_value for ncview.
  ! Procedure:
  !   - Create 64-bit offset file with NF90_NOFILL create flag and define dims
  !   - Define Time, z_l, and dz with explicit fill attributes
  !   - Write coordinate vectors and single-call 3D slab, then close
  ! ----------------------------------------------------------------------------
  subroutine write_dz_nc(nc_filename, nx, ny, nz, dz_out, z_levels, time_days, fill_val)
    character(len=*), intent(in) :: nc_filename      ! output NetCDF path
    integer,          intent(in) :: nx, ny, nz       ! output grid dimensions
    real,             intent(in) :: dz_out(nx, ny, nz) ! z* layer thicknesses (m)
    real,             intent(in) :: z_levels(nz)     ! nominal z_l coordinates (m)
    real,             intent(in) :: fill_val         ! NetCDF fill/missing value
    double precision, intent(in) :: time_days        ! archive timestamp (days)

    integer          :: ncid, dimids(4), xh_dimid, yh_dimid, zl_dimid, time_dimid ! NetCDF IDs
    integer          :: varid_dz, varid_zl, varid_time                           ! variable IDs
    integer          :: start4(4), count4(4)                                      ! hyperslab bounds
    double precision :: tvec(1)                                                    ! time record buffer

    call check_nc(nf90_create(trim(nc_filename), &
                  ior(nf90_clobber, ior(nf90_64bit_offset, nf90_nofill)), ncid))

    call check_nc(nf90_def_dim(ncid, 'xh', nx, xh_dimid))
    call check_nc(nf90_def_dim(ncid, 'yh', ny, yh_dimid))
    call check_nc(nf90_def_dim(ncid, 'z_l', nz, zl_dimid))
    call check_nc(nf90_def_dim(ncid, 'Time', NF90_UNLIMITED, time_dimid))

    call check_nc(nf90_def_var(ncid, 'Time', NF90_DOUBLE, (/ time_dimid /), varid_time))
    call check_nc(nf90_put_att(ncid, varid_time, 'units', 'days'))
    call check_nc(nf90_put_att(ncid, varid_time, 'cartesian_axis', 'T'))

    call check_nc(nf90_def_var(ncid, 'z_l', NF90_FLOAT, (/ zl_dimid /), varid_zl))
    call check_nc(nf90_put_att(ncid, varid_zl, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_zl, 'positive', 'down'))
    call check_nc(nf90_put_att(ncid, varid_zl, 'cartesian_axis', 'Z'))

    dimids = (/ xh_dimid, yh_dimid, zl_dimid, time_dimid /)
    call check_nc(nf90_def_var(ncid, 'dz', NF90_FLOAT, dimids, varid_dz))
    call check_nc(nf90_def_var_fill(ncid, varid_dz, NF90_FILL, fill_val))
    call check_nc(nf90_put_att(ncid, varid_dz, '_FillValue', fill_val))
    call check_nc(nf90_put_att(ncid, varid_dz, 'missing_value', fill_val))
    call check_nc(nf90_put_att(ncid, varid_dz, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_dz, 'long_name', 'z* layer thickness with SSH adjustment'))

    call check_nc(nf90_enddef(ncid))

    tvec(1) = time_days
    call check_nc(nf90_put_var(ncid, varid_time, tvec, start=(/ 1 /), count=(/ 1 /)))
    call check_nc(nf90_put_var(ncid, varid_zl, z_levels))

    start4 = (/ 1, 1, 1, 1 /)
    count4 = (/ nx, ny, nz, 1 /)
    call check_nc(nf90_put_var(ncid, varid_dz, dz_out, start=start4, count=count4))

    call check_nc(nf90_close(ncid))
  end subroutine write_dz_nc

  ! ----------------------------------------------------------------------------
  ! Subroutine: remap_column_layer2c
  ! Description: Conservative column remapping from HYCOM native layers (dp_m,
  !              src_kdm) onto z* target layer thicknesses (dz_kz), adapted from
  !              layer2c in HYCOM-tools:
  !              https://github.com/HYCOM/HYCOM-tools/blob/682ecaa0c464b85341f6be76275bf82db916823f/archive/src/layer2z.f#L641
  ! Procedure:
  !   - Build cumulative HYCOM layer interfaces z_src(0:kdm) from dp_m (m)
  !   - Build cumulative target z* interfaces z_dst(0:kz) from dz_kz (m)
  !   - Integrate overlapping intervals [max(z_src_l, z_dst_k), min(z_src_r, z_dst_k+1)]
  !     (itype=0 piecewise-constant; itype>=1 uses piecewise-constant fallback until
  !      PLM/PPM/PCHIP slope limiters are wired, clamping any zero-thickness bin)
  ! ----------------------------------------------------------------------------
  subroutine remap_column_layer2c(kdm, dp_m, src_col, kz, dz_kz, itype, spval, dst_col)
    integer, intent(in)  :: kdm, kz, itype          ! source layers, target z* layers, interp flag
    real,    intent(in)  :: dp_m(kdm), src_col(kdm) ! HYCOM thickness (m) & tracer column
    real,    intent(in)  :: dz_kz(kz)               ! target z* layer thicknesses (m)
    real,    intent(in)  :: spval                   ! HYCOM fill/missing value
    real,    intent(out) :: dst_col(kz)             ! remapped tracer on z* layers

    integer :: k, l                                 ! target and source indices
    real    :: z_src(0:kdm), z_dst(0:kz)            ! cumulative layer interfaces (m)
    real    :: z0, z1, ov, num, den, val            ! overlap bounds, integral & mean
    real    :: src_tot, dst_tot                     ! total source/target column heights

    dst_col = spval

    z_src(0) = 0.0
    src_tot  = 0.0
    do l = 1, kdm
      if (dp_m(l) > 0.0 .and. dp_m(l) < 0.5 * spval .and. dp_m(l) == dp_m(l)) then
        src_tot = src_tot + dp_m(l)
      end if
      z_src(l) = src_tot
    end do
    if (src_tot <= 0.0) return

    z_dst(0) = 0.0
    dst_tot  = 0.0
    do k = 1, kz
      if (dz_kz(k) > 0.0 .and. dz_kz(k) < 0.5 * spval .and. dz_kz(k) == dz_kz(k)) then
        dst_tot = dst_tot + dz_kz(k)
      end if
      z_dst(k) = dst_tot
    end do
    if (dst_tot <= 0.0) return

    ! itype=0 (sample/PCM) is active; higher itype values fall back to conservative PCM
    ! until slope-limited PLM/PPM/PCHIP reconstructions are added.
    do k = 1, kz
      if (dz_kz(k) <= 0.0 .or. dz_kz(k) >= 0.5 * spval .or. dz_kz(k) /= dz_kz(k)) cycle
      z0 = z_dst(k - 1)
      z1 = z_dst(k)
      num = 0.0
      den = 0.0
      do l = 1, kdm
        if (src_col(l) >= 0.5 * spval .or. src_col(l) /= src_col(l)) cycle
        ov = min(z1, z_src(l)) - max(z0, z_src(l - 1))
        if (ov > 0.0) then
          num = num + ov * src_col(l)
          den = den + ov
        end if
      end do
      if (den > 0.0) then
        dst_col(k) = num / den
      else if (k > 1 .and. dst_col(k - 1) < 0.5 * spval) then
        dst_col(k) = dst_col(k - 1)
      else
        val = 0.0
        do l = kdm, 1, -1
          if (src_col(l) < 0.5 * spval .and. src_col(l) == src_col(l)) then
            val = src_col(l)
            exit
          end if
        end do
        dst_col(k) = val
      end if
    end do
  end subroutine remap_column_layer2c

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_tracer_nc
  ! Description: Writes 64-bit offset 3D tracer NetCDF (xh, yh, z_l, Time)
  !              with NF90_FILL, _FillValue, and missing_value for ncview.
  ! ----------------------------------------------------------------------------
  subroutine write_tracer_nc(nc_filename, var_name, units_str, long_name_str, &
                             nx, ny, nz, fld_out, z_levels, time_days, fill_val)
    character(len=*), intent(in) :: nc_filename, var_name, units_str, long_name_str
    integer,          intent(in) :: nx, ny, nz
    real,             intent(in) :: fld_out(nx, ny, nz), z_levels(nz), fill_val
    double precision, intent(in) :: time_days

    integer          :: ncid, dimids(4), xh_dimid, yh_dimid, zl_dimid, time_dimid
    integer          :: varid_fld, varid_zl, varid_time
    integer          :: start4(4), count4(4)
    double precision :: tvec(1)

    call check_nc(nf90_create(trim(nc_filename), &
                  ior(nf90_clobber, ior(nf90_64bit_offset, nf90_nofill)), ncid))

    call check_nc(nf90_def_dim(ncid, 'xh', nx, xh_dimid))
    call check_nc(nf90_def_dim(ncid, 'yh', ny, yh_dimid))
    call check_nc(nf90_def_dim(ncid, 'z_l', nz, zl_dimid))
    call check_nc(nf90_def_dim(ncid, 'Time', NF90_UNLIMITED, time_dimid))

    call check_nc(nf90_def_var(ncid, 'Time', NF90_DOUBLE, (/ time_dimid /), varid_time))
    call check_nc(nf90_put_att(ncid, varid_time, 'units', 'days'))
    call check_nc(nf90_put_att(ncid, varid_time, 'cartesian_axis', 'T'))

    call check_nc(nf90_def_var(ncid, 'z_l', NF90_FLOAT, (/ zl_dimid /), varid_zl))
    call check_nc(nf90_put_att(ncid, varid_zl, 'units', 'm'))
    call check_nc(nf90_put_att(ncid, varid_zl, 'positive', 'down'))
    call check_nc(nf90_put_att(ncid, varid_zl, 'cartesian_axis', 'Z'))

    dimids = (/ xh_dimid, yh_dimid, zl_dimid, time_dimid /)
    call check_nc(nf90_def_var(ncid, trim(var_name), NF90_FLOAT, dimids, varid_fld))
    call check_nc(nf90_def_var_fill(ncid, varid_fld, NF90_FILL, fill_val))
    call check_nc(nf90_put_att(ncid, varid_fld, '_FillValue', fill_val))
    call check_nc(nf90_put_att(ncid, varid_fld, 'missing_value', fill_val))
    call check_nc(nf90_put_att(ncid, varid_fld, 'units', trim(units_str)))
    call check_nc(nf90_put_att(ncid, varid_fld, 'long_name', trim(long_name_str)))

    call check_nc(nf90_enddef(ncid))

    tvec(1) = time_days
    call check_nc(nf90_put_var(ncid, varid_time, tvec, start=(/ 1 /), count=(/ 1 /)))
    call check_nc(nf90_put_var(ncid, varid_zl, z_levels))

    start4 = (/ 1, 1, 1, 1 /)
    count4 = (/ nx, ny, nz, 1 /)
    call check_nc(nf90_put_var(ncid, varid_fld, fld_out, start=start4, count=count4))

    call check_nc(nf90_close(ncid))
  end subroutine write_tracer_nc

  ! ----------------------------------------------------------------------------
  ! Subroutine: find_archv_layer_record
  ! Description: Finds the 1-based direct-access .a record index for a 3D
  !              layered field (e.g., thknss, temp, salin) at layer k_target
  !              by scanning .b metadata lines after the 'field ... time step'
  !              header, matching HYCOM's nlay-spaced record layout.
  ! ----------------------------------------------------------------------------
  subroutine find_archv_layer_record(b_filename, field_name, k_target, nlay, krec, found)
    character(len=*), intent(in)  :: b_filename, field_name
    integer,          intent(in)  :: k_target, nlay
    integer,          intent(out) :: krec
    logical,          intent(out) :: found

    character(len=512) :: line, rest, tok
    integer            :: unit_b, ios, rec_idx, occ_idx, k_layer, eq_pos, sp_pos, ios_tok
    integer            :: nstep_dummy
    real               :: time_dummy, sigma_dummy
    logical            :: past_header

    found   = .false.
    krec    = 0
    occ_idx = 0

    open(newunit=unit_b, file=trim(b_filename), status='old', action='read', iostat=ios)
    if (ios /= 0) return

    past_header = .false.
    rec_idx     = 0

    do
      read(unit_b, '(A)', iostat=ios) line
      if (ios /= 0) exit

      if (.not. past_header) then
        if (index(line, 'field') > 0 .and. index(line, 'time step') > 0) then
          past_header = .true.
        end if
        cycle
      end if

      line = adjustl(line)
      if (len_trim(line) == 0) cycle

      rec_idx = rec_idx + 1

      eq_pos = index(line, '=')
      sp_pos = index(line, ' ')
      if (eq_pos > 1 .and. (sp_pos == 0 .or. eq_pos < sp_pos)) then
        tok  = line(1:eq_pos - 1)
        rest = adjustl(line(eq_pos + 1:))
      else if (sp_pos > 1) then
        tok  = line(1:sp_pos - 1)
        rest = adjustl(line(sp_pos + 1:))
      else
        tok  = line
        rest = ''
      end if

      if (trim(tok) == trim(field_name)) then
        occ_idx = occ_idx + 1
        k_layer = -1
        if (len_trim(rest) > 0) then
          read(rest, *, iostat=ios_tok) nstep_dummy, time_dummy, k_layer, sigma_dummy
          if (ios_tok /= 0) k_layer = -1
        end if

        if (k_layer == k_target .or. (k_layer < 0 .and. occ_idx == k_target)) then
          krec  = rec_idx
          found = .true.
          exit
        end if
      end if
    end do

    close(unit_b)
  end subroutine find_archv_layer_record

  ! ----------------------------------------------------------------------------
  ! Subroutine: map_u_drop_top_row
  ! Description: Maps a 2D h-grid field onto staggered u-faces (xq, yh), rows 1..jdm-1.
  ! Procedure:
  !   - Wrap i periodically (im1 = i - 1, 1 -> idm) and drop northernmost seam row j = jdm
  !   - Average when both adjacent wet cells are valid; fall back to a single valid wet cell
  !   - Leave dry or non-finite faces at spval
  ! ----------------------------------------------------------------------------
  subroutine map_u_drop_top_row(fld, depth, idm, jdm, spval, fld_u)
    integer, intent(in)  :: idm, jdm
    real,    intent(in)  :: fld(idm, jdm), depth(idm, jdm), spval
    real,    intent(out) :: fld_u(idm, jdm - 1)

    integer :: i, j, im1
    logical :: wet_c, wet_w

    fld_u = spval
    do j = 1, jdm - 1
      do i = 1, idm
        im1 = i - 1
        if (im1 < 1) im1 = idm
        wet_c = (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
                 fld(i, j) < 0.5 * spval .and. fld(i, j) == fld(i, j))
        wet_w = (depth(im1, j) > 0.0 .and. depth(im1, j) < 0.5 * spval .and. &
                 fld(im1, j) < 0.5 * spval .and. fld(im1, j) == fld(im1, j))
        if (wet_c .and. wet_w) then
          fld_u(i, j) = 0.5 * (fld(im1, j) + fld(i, j))
        else if (wet_c) then
          fld_u(i, j) = fld(i, j)
        else if (wet_w) then
          fld_u(i, j) = fld(im1, j)
        end if
      end do
    end do
  end subroutine map_u_drop_top_row

  ! ----------------------------------------------------------------------------
  ! Subroutine: map_v_drop_top_row
  ! Description: Maps a 2D h-grid field onto staggered v-faces (xh, yq), rows 1..jdm-1.
  ! Procedure:
  !   - Use southern neighbor (i, j - 1) for j > 1 and drop northernmost seam row j = jdm
  !   - Average when both adjacent wet cells are valid; fall back to a single valid wet cell
  !   - Leave dry or non-finite faces at spval
  ! ----------------------------------------------------------------------------
  subroutine map_v_drop_top_row(fld, depth, idm, jdm, spval, fld_v)
    integer, intent(in)  :: idm, jdm
    real,    intent(in)  :: fld(idm, jdm), depth(idm, jdm), spval
    real,    intent(out) :: fld_v(idm, jdm - 1)

    integer :: i, j
    logical :: wet_c, wet_s

    fld_v = spval
    do j = 1, jdm - 1
      do i = 1, idm
        wet_c = (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
                 fld(i, j) < 0.5 * spval .and. fld(i, j) == fld(i, j))
        wet_s = .false.
        if (j > 1) then
          wet_s = (depth(i, j - 1) > 0.0 .and. depth(i, j - 1) < 0.5 * spval .and. &
                   fld(i, j - 1) < 0.5 * spval .and. fld(i, j - 1) == fld(i, j - 1))
        end if
        if (wet_c .and. wet_s) then
          fld_v(i, j) = 0.5 * (fld(i, j - 1) + fld(i, j))
        else if (wet_c) then
          fld_v(i, j) = fld(i, j)
        else if (wet_s) then
          fld_v(i, j) = fld(i, j - 1)
        end if
      end do
    end do
  end subroutine map_v_drop_top_row

  ! ----------------------------------------------------------------------------
  ! Subroutine: compute_face_thickness_3d
  ! Description: Averages a 3D h-grid thickness field onto staggered u or v faces.
  ! Procedure:
  !   - For face U, average (i-1, j) and (i, j) with periodic wrap in i
  !   - For face V, average (i, j-1) and (i, j) with j > 1
  !   - Preserve single-sided wet faces and mark dry or non-finite faces with spval
  ! ----------------------------------------------------------------------------
  subroutine compute_face_thickness_3d(h_3d, depth, idm, jdm, nz, face, spval, h_face)
    integer,          intent(in)  :: idm, jdm, nz
    character(len=1), intent(in)  :: face
    real,             intent(in)  :: h_3d(idm, jdm, nz), depth(idm, jdm), spval
    real,             intent(out) :: h_face(idm, jdm, nz)

    integer :: i, j, k, im1
    real    :: h1, h2
    logical :: w1, w2

    h_face = 0.0
    do k = 1, nz
      do j = 1, jdm
        do i = 1, idm
          if (face == 'U' .or. face == 'u') then
            im1 = i - 1
            if (im1 < 1) im1 = idm
            w1 = (depth(im1, j) > 0.0 .and. depth(im1, j) < 0.5 * spval .and. &
                  h_3d(im1, j, k) < 0.5 * spval .and. h_3d(im1, j, k) == h_3d(im1, j, k))
            w2 = (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
                  h_3d(i, j, k) < 0.5 * spval .and. h_3d(i, j, k) == h_3d(i, j, k))
            h1 = merge(h_3d(im1, j, k), 0.0, w1)
            h2 = merge(h_3d(i, j, k),   0.0, w2)
            if (w1 .and. w2) then
              h_face(i, j, k) = 0.5 * (h1 + h2)
            else if (w1 .or. w2) then
              h_face(i, j, k) = h1 + h2
            else
              h_face(i, j, k) = spval
            end if
          else
            w1 = .false.
            h1 = 0.0
            if (j > 1) then
              w1 = (depth(i, j - 1) > 0.0 .and. depth(i, j - 1) < 0.5 * spval .and. &
                    h_3d(i, j - 1, k) < 0.5 * spval .and. h_3d(i, j - 1, k) == h_3d(i, j - 1, k))
              if (w1) h1 = h_3d(i, j - 1, k)
            end if
            w2 = (depth(i, j) > 0.0 .and. depth(i, j) < 0.5 * spval .and. &
                  h_3d(i, j, k) < 0.5 * spval .and. h_3d(i, j, k) == h_3d(i, j, k))
            h2 = merge(h_3d(i, j, k), 0.0, w2)
            if (w1 .and. w2) then
              h_face(i, j, k) = 0.5 * (h1 + h2)
            else if (w1 .or. w2) then
              h_face(i, j, k) = h1 + h2
            else
              h_face(i, j, k) = spval
            end if
          end if
        end do
      end do
    end do
  end subroutine compute_face_thickness_3d

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_vel_nc
  ! Description: Writes a 64bit_offset NetCDF file for staggered u or v currents.
  ! Procedure:
  !   - Define (x_dim_name, y_dim_name, z_l, Time) with (xq, yh) for u or (xh, yq) for v
  !   - Attach _FillValue, missing_value, and NF90_FILL_REAL for MOM6/ncview masking
  !   - Write coordinate axes, Time, and remapped 3D velocity snapshot
  ! ----------------------------------------------------------------------------
  ! Subroutine: write_vel_nc
  ! Description: Writes a 64bit_offset NetCDF file for staggered u or v currents.
  ! Procedure:
  !   - Define (x_dim_name, y_dim_name, z_l, Time) with (xq, yh) for u or (xh, yq) for v
  !   - Attach _FillValue, missing_value, and NF90_FILL_REAL for MOM6/ncview masking
  !   - Write coordinate axes, Time, and remapped 3D velocity snapshot
  subroutine write_vel_nc(out_nc, var_name, x_dim_name, y_dim_name, nx, ny, nz, &
                          vel, z_levels, time_val, fill_val)
    use netcdf
    character(len=*), intent(in) :: out_nc, var_name, x_dim_name, y_dim_name
    integer,          intent(in) :: nx, ny, nz
    real,             intent(in) :: vel(nx, ny, nz), z_levels(nz), fill_val
    double precision, intent(in) :: time_val

    integer :: ncid, dim_x, dim_y, dim_z, dim_t, varid, x_id, y_id, z_id, t_id, i, st
    real, allocatable :: x_coord(:), y_coord(:)

    allocate(x_coord(nx), y_coord(ny))
    x_coord = (/ (real(i), i = 1, nx) /)
    y_coord = (/ (real(i), i = 1, ny) /)

    st = nf90_create(trim(out_nc), ior(NF90_CLOBBER, NF90_64BIT_OFFSET), ncid)
    call nf_check(st, 'nf90_create vel')

    call nf_check(nf90_def_dim(ncid, trim(x_dim_name), nx, dim_x), 'def_dim x')
    call nf_check(nf90_def_dim(ncid, trim(y_dim_name), ny, dim_y), 'def_dim y')
    call nf_check(nf90_def_dim(ncid, 'z_l', nz, dim_z), 'def_dim z_l')
    call nf_check(nf90_def_dim(ncid, 'Time', NF90_UNLIMITED, dim_t), 'def_dim Time')

    call nf_check(nf90_def_var(ncid, trim(x_dim_name), NF90_FLOAT, (/dim_x/), varid=x_id), 'def x')
    call nf_check(nf90_def_var(ncid, trim(y_dim_name), NF90_FLOAT, (/dim_y/), varid=y_id), 'def y')
    call nf_check(nf90_def_var(ncid, 'z_l', NF90_FLOAT, (/dim_z/), varid=z_id), 'def z_l')
    call nf_check(nf90_def_var(ncid, 'Time', NF90_DOUBLE, (/dim_t/), varid=t_id), 'def Time')

    call nf_check(nf90_def_var(ncid, trim(var_name), NF90_FLOAT, &
                               (/dim_x, dim_y, dim_z, dim_t/), varid=varid), 'def vel')
    call nf_check(nf90_def_var_fill(ncid, varid, NF90_FILL, fill_val), 'def_var_fill vel')
    call nf_check(nf90_put_att(ncid, varid, '_FillValue', fill_val), 'put _FillValue')
    call nf_check(nf90_put_att(ncid, varid, 'missing_value', fill_val), 'put missing_value')
    call nf_check(nf90_put_att(ncid, varid, 'units', 'm s-1'), 'put units')
    call nf_check(nf90_put_att(ncid, varid, 'long_name', &
                               'Total velocity remapped conservatively to z* layers'), 'put long_name')

    call nf_check(nf90_enddef(ncid), 'enddef vel')

    call nf_check(nf90_put_var(ncid, x_id, x_coord), 'put x')
    call nf_check(nf90_put_var(ncid, y_id, y_coord), 'put y')
    call nf_check(nf90_put_var(ncid, z_id, z_levels), 'put z_l')
    call nf_check(nf90_put_var(ncid, t_id, (/time_val/)), 'put Time')

    call nf_check(nf90_put_var(ncid, varid, reshape(vel, (/nx, ny, nz, 1/))), 'put vel')
    call nf_check(nf90_close(ncid), 'close vel')
    deallocate(x_coord, y_coord)
  contains
    subroutine nf_check(status, ctx)
      integer,          intent(in) :: status
      character(len=*), intent(in) :: ctx
      if (status /= NF90_NOERR) then
        write(6,*) 'NetCDF error in ', trim(ctx), ': ', trim(nf90_strerror(status))
        call exit(5)
      end if
    end subroutine nf_check
  end subroutine write_vel_nc
end module hycom_io_utils
