program test_proc
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert_equal_int, &
        test_assert_equal_str, test_assert, test_suite_summary, test_suite_exit
    use fx_proc, only: proc_exec, proc_exec_silent, proc_result_t, proc_tmpfile, &
        proc_file_read, proc_file_write
    implicit none
    type(test_suite_t) :: suite
    type(proc_result_t) :: result
    character(len=:), allocatable :: path, text
    integer :: code, n, ierr

    call test_suite_init(suite, 'fx_proc')
    call proc_exec([character(len=60) :: 'sh', '-c', 'printf "$1"; printf err >&2; exit 3', 'sh', 'a  b'], &
        5, result)
    call test_assert_equal_int(suite, 3, result%exit_code, 'exit code')
    call test_assert_equal_str(suite, 'a  b', result%stdout_text, 'output')
    call test_assert_equal_str(suite, 'err', result%stderr_text, 'error output')
    call proc_exec_silent([character(len=20) :: 'sh', '-c', 'kill -9 $$'], 3, code)
    call test_assert_equal_int(suite, 137, code, 'ended by signal 9')
    call proc_exec_silent(['fx-has-no-such-program'], 1, code)
    call test_assert_equal_int(suite, 127, code, 'missing program')

    ! a program without the permission to run
    call proc_tmpfile('', path)
    call proc_file_write(path, 'no program', 10, ierr)
    call proc_exec_silent([path], 1, code)
    call test_assert(suite, code == 126 .or. code == 127, 'file that is no program')

    ! what it leaves behind goes on
    call proc_exec([character(len=200) :: 'sh', '-c', &
        '(sleep 0.3; printf late > "$0") >/dev/null 2>&1 &', path], 4, result)
    call test_assert_equal_int(suite, 0, result%exit_code, 'program with a descendant')
    call proc_exec_silent([character(len=20) :: 'sleep', '1'], 2, code)
    call proc_file_read(path, text, n, ierr)
    call test_assert_equal_str(suite, 'late', text, 'the descendant finished')
    call proc_exec_silent([character(len=len(path)) :: 'rm', path], 2, code)
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_proc
