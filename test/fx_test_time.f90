module fx_test_time
    !! Ages files for tests of retention, in seconds since 1970.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t
    use fortstd_system, only: file_set_modified, time_now
    implicit none
    private
    public :: set_mtime, unix_time

    integer(int64), parameter :: SECOND = 1000000000_int64

contains

    integer(int64) function unix_time()
        unix_time = time_now() / SECOND
    end function unix_time

    integer function set_mtime(path, mtime) result(ierr)
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: mtime
        type(status_t) :: status

        call file_set_modified(path, mtime * SECOND, status)
        ierr = status%code
    end function set_mtime

end module fx_test_time
