program test_netcdf_time
  use iso_c_binding
  use, intrinsic :: ieee_exceptions
  use netcdf_c_api_interfaces
  use netcdf4_support
  implicit none
  integer(c_int), parameter :: nc_short=3, nc_int=4, nc_double=6, nc_int64=10, nc_netcdf4=4096, nc_noclobber=4

  call verify(nc_short, [-2d0, 0d0, 4d0])
  call verify(nc_int, [-65536d0, 0d0, 65536d0])
  call verify(nc_float, [-1.5d0, 0d0, 3.25d0])
  call verify(nc_double, [-1.125d0, 0d0, 3.875d0])
  call verify(nc_int64, [0d0, 1d0, 31d0])
  call verify(nc_int64, [-7d0, -6d0, -5d0, -4d0])
  call verify(nc_int64, [-8d0])
  call verify(nc_int64, [16777217d0, 16777218d0])

contains

  subroutine verify(xtype, days)
    integer(c_int), intent(in) :: xtype
    real(c_double), intent(in) :: days(:)
    type(T_NETCDF4_FILE) :: file
    character(*), parameter :: path='test_netcdf_time.nc', units='days since 1979-10-01'
    integer(c_int) :: id, t, x, y, vt, vx, vy, vz
    integer :: lu, stat
    character(256) :: line
    type(ieee_status_type) :: saved_status

    ! Match nf_create during HDF5 initialization, then restore the test environment.
    call ieee_get_status(saved_status)
    call ieee_set_halting_mode(ieee_invalid, .false.)
    call ieee_set_halting_mode(ieee_divide_by_zero, .false.)
    call ieee_set_halting_mode(ieee_overflow, .false.)
    stat = nc_create(path//c_null_char, ior(nc_netcdf4, nc_noclobber), id)
    call ieee_set_status(saved_status)
    call check(stat)
    call check(nc_def_dim(id, 'time'//c_null_char, size(days,kind=c_size_t), t))
    call check(nc_def_dim(id, 'x'//c_null_char, 3_c_size_t, x))
    call check(nc_def_dim(id, 'y'//c_null_char, 3_c_size_t, y))
    call check(nc_def_var(id, 'time'//c_null_char, xtype, 1, [t], vt))
    call check(nc_put_att_text(id, vt, 'units'//c_null_char, len(units,kind=c_size_t), units))
    call check(nc_def_var(id, 'x'//c_null_char, nc_double, 1, [x], vx))
    call check(nc_def_var(id, 'y'//c_null_char, nc_double, 1, [y], vy))
    call check(nc_def_var(id, 'z'//c_null_char, nc_float, 3, [t,y,x], vz))
    call check(nc_enddef(id))
    call check(nc_put_var_double(id, vt, days))
    call check(nc_put_var_double(id, vx, [0d0, 1d0, 2d0]))
    call check(nc_put_var_double(id, vy, [2d0, 1d0, 0d0]))
    call check(nc_close(id))

    call netcdf_open_and_prepare_for_merging(file, path)
    if (file%iVarType(NC_TIME) /= xtype) error stop 'Wrong time type'
    if (any(file%dpFirstAndLastTimeValues /= [days(1), days(size(days))])) error stop 'Wrong time endpoints'
    if (any(file%rDateTimeValues /= days)) error stop 'Wrong time vector'
    if (xtype == nc_int64) then
      open(newunit=lu, status='scratch', form='formatted')
      call netcdf_dump_cdl(file, lu)
      rewind(lu)
      do
        read(lu,'(a)',iostat=stat) line
        if (stat /= 0) error stop 'Missing int64 time in CDL'
        if (index(line, 'int64 time (time=') > 0) exit
      end do
      close(lu)
    end if
    print *, xtype, file%dpFirstAndLastTimeValues
    call netcdf_close_file(file)
    call netcdf_deallocate_data_struct(file)
    open(newunit=lu, file=path, status='old')
    close(lu, status='delete')
  end subroutine

  subroutine check(status)
    integer(c_int), intent(in) :: status
    if (status /= 0) error stop status
  end subroutine
end program
