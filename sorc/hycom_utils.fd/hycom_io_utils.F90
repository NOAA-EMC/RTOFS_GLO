! ==============================================================================
! Module: hycom_io_utils
! Description: Utility routines for reading/writing HYCOM (archive/depth) files:
! - (b-file) metadata & record lookup, (a-file) direct-access, grid mappers,
!   smooth/itype validation helpers, and NetCDF diagnostics/extractors.
! ==============================================================================

module hycom_io_utils
  use netcdf
  implicit none
  private
  public :: read_archv_meta, read_da_record, open_da_file, &
            write_da_record, write_depth_b, write_anom_nc, &
            find_archv_record, read_depths_z_levels, &
            map_h_drop_top_row, write_ssh_nc, &
            validate_smooth_itype, log_smooth_itype_context

contains

  ! ----------------------------------------------------------------------------
  ! Subroutine: validate_smooth_itype
  ! ----------------------------------------------------------------------------
  subroutine validate_smooth_itype(smooth, itype, strict_exit)
    integer, intent(inout)        :: smooth, itype
    logical, intent(in), optional :: strict_exit

    logical :: do_exit
    integer :: orig_smooth, orig_itype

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
  ! ----------------------------------------------------------------------------
  subroutine log_smooth_itype_context(varname, smooth, itype)
    character(len=*), intent(in) :: varname
    integer,          intent(in) :: smooth, itype

    character(len=32) :: vname, smooth_desc, itype_desc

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
  ! ----------------------------------------------------------------------------
  subroutine open_da_file(iunit, filename, file_status, file_recl)
    integer, intent(in)          :: iunit
    character(len=*), intent(in) :: filename
    character(len=*), intent(in) :: file_status
    integer, intent(in)          :: file_recl
    integer                      :: ios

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
  ! ----------------------------------------------------------------------------
  subroutine read_da_record(a, idm, jdm, krec, iunit, filename)
    integer, intent(in)          :: idm, jdm, krec, iunit
    real, intent(out)            :: a(idm, jdm)
    character(len=*), intent(in) :: filename
    integer                      :: ios

    read(iunit, rec=krec, iostat=ios) a
    if (ios /= 0) then
      write(6,*) 'Error: cannot read record ', krec, ' from file ', trim(filename)
      call exit(4)
    end if
  end subroutine read_da_record

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_da_record
  ! ----------------------------------------------------------------------------
  subroutine write_da_record(a, idm, jdm, krec, iunit, npad, spval)
    integer, intent(in) :: idm, jdm, krec, iunit, npad
    real, intent(in)    :: a(idm, jdm), spval
    real                :: pad(4096)
    integer             :: ios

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
  ! ----------------------------------------------------------------------------
  subroutine write_depth_b(orig_b, corr_b, dmin, dmax)
    character(len=*), intent(in) :: orig_b, corr_b
    real, intent(in)             :: dmin, dmax
    integer                      :: ios, k, u_orig, u_corr
    character(len=240)           :: cline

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
  ! ----------------------------------------------------------------------------
  subroutine write_anom_nc(nc_filename, idm, jdm, anom, depth_orig, depth_corr, spval)
    character(len=*), intent(in) :: nc_filename
    integer, intent(in)          :: idm, jdm
    real, intent(in)             :: anom(idm, jdm), depth_orig(idm, jdm), depth_corr(idm, jdm)
    real, intent(in)             :: spval

    integer :: ncid, dimids(2), nx_dimid, ny_dimid
    integer :: varid_anom, varid_orig, varid_corr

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

  subroutine check_nc(status)
    integer, intent(in) :: status
    if (status /= nf90_noerr) then
      write(6,*) 'NetCDF Error: ', trim(nf90_strerror(status))
      call exit(5)
    end if
  end subroutine check_nc

  ! ----------------------------------------------------------------------------
  ! Subroutine: read_archv_meta
  ! ----------------------------------------------------------------------------
  subroutine read_archv_meta(filename_b, iexpt, yrflag, idm, jdm, kdm, nsurf, nlay, thbase, sigma, time)
    character(len=*), intent(in)  :: filename_b
    integer, intent(out)          :: iexpt, yrflag, idm, jdm, kdm, nsurf, nlay
    real, intent(out)             :: thbase, sigma(99), time

    integer            :: ios, k, l, unit_b
    character(len=6)   :: cvarin
    character(len=240) :: cline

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
  ! Description: Finds the 1-based direct-access record index in archv.a for a
  !              field using the companion .b file, counting only after the
  !              'field ... time step' header line.
  ! ----------------------------------------------------------------------------
  subroutine find_archv_record(filename_b, field_name, krec_out, found)
    character(len=*), intent(in)  :: filename_b, field_name
    integer,          intent(out) :: krec_out
    logical,          intent(out) :: found

    integer            :: unit_b, ios, irec, eq_pos
    character(len=240) :: cline
    character(len=8)   :: target_name, rec_name
    logical            :: in_records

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
  ! ----------------------------------------------------------------------------
  subroutine read_depths_z_levels(filename, kz, z_levels)
    character(len=*), intent(in)   :: filename
    integer,          intent(out)  :: kz
    real, allocatable, intent(out) :: z_levels(:)

    integer            :: unit_z, ios, k, idx
    character(len=240) :: cline
    real               :: zval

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
  ! ----------------------------------------------------------------------------
  subroutine map_h_drop_top_row(fld_in, depth_in, idm, jdm, spval, fld_out)
    integer, intent(in)  :: idm, jdm
    real,    intent(in)  :: fld_in(idm, jdm), depth_in(idm, jdm), spval
    real,    intent(out) :: fld_out(idm, jdm - 1)

    integer :: i, j

    do j = 2, jdm
      do i = 1, idm
        if (depth_in(i, j) > 0.0 .and. depth_in(i, j) < 0.5 * spval .and. &
            fld_in(i, j) < 0.5 * spval) then
          fld_out(i, j - 1) = fld_in(i, j)
        else
          fld_out(i, j - 1) = spval
        end if
      end do
    end do
  end subroutine map_h_drop_top_row

  ! ----------------------------------------------------------------------------
  ! Subroutine: write_ssh_nc
  ! ----------------------------------------------------------------------------
  subroutine write_ssh_nc(nc_filename, nx, ny, ssh_out, time_days, fill_val)
    character(len=*), intent(in) :: nc_filename
    integer,          intent(in) :: nx, ny
    real,             intent(in) :: ssh_out(nx, ny), fill_val
    double precision, intent(in) :: time_days

    integer          :: ncid, dimids(3), xh_dimid, yh_dimid, time_dimid
    integer          :: varid_ssh, varid_time
    integer          :: start3(3), count3(3)
    double precision :: tvec(1)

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

end module hycom_io_utils
