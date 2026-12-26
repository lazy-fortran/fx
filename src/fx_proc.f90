module fx_proc
    use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_info, file_open, file_close, &
        file_read_all, file_write_at, folder_exists, folder_list, folder_temporary, &
        random_name, system_process_id, CREATE_OR_EMPTY, KIND_FILE, KIND_FOLDER, &
        KIND_LINK, MUST_CREATE, OPEN_WRITE
    implicit none
    private

    integer, parameter :: PATH_MAX_LEN = 4096

    type, public :: proc_result_t
        integer :: exit_code = -1
        character(len=:), allocatable :: stdout_text
        character(len=:), allocatable :: stderr_text
    end type proc_result_t

    ! C function interfaces
    interface
        integer(c_int) function fx_c_exec(argv, n_argv, stdout_buf, &
                stdout_len, stderr_buf, stderr_len) bind(C)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: argv(*)
            integer(c_int), intent(in), value :: n_argv
            character(kind=c_char), intent(out) :: stdout_buf(*)
            integer(c_int), intent(inout) :: stdout_len
            character(kind=c_char), intent(out) :: stderr_buf(*)
            integer(c_int), intent(inout) :: stderr_len
        end function fx_c_exec

        integer(c_int) function fx_c_exec_silent(argv, n_argv) bind(C)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: argv(*)
            integer(c_int), intent(in), value :: n_argv
        end function fx_c_exec_silent

        integer(c_int) function fx_c_kill(pid, signal) bind(C)
            import :: c_int
            integer(c_int), intent(in), value :: pid
            integer(c_int), intent(in), value :: signal
        end function fx_c_kill

        integer(c_int) function fx_c_inotify_init() bind(C)
            import :: c_int
        end function fx_c_inotify_init

        integer(c_int) function fx_c_inotify_add_watch(fd, path, mask) &
                bind(C)
            import :: c_int, c_char
            integer(c_int), intent(in), value :: fd
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), intent(in), value :: mask
        end function fx_c_inotify_add_watch

        integer(c_int) function fx_c_inotify_rm_watch(fd, wd) bind(C)
            import :: c_int
            integer(c_int), intent(in), value :: fd
            integer(c_int), intent(in), value :: wd
        end function fx_c_inotify_rm_watch

        integer(c_int) function fx_c_inotify_poll(fd, path_buf, path_len, &
                event_type, timeout_ms) bind(C)
            import :: c_int, c_char
            integer(c_int), intent(in), value :: fd
            character(kind=c_char), intent(out) :: path_buf(*)
            integer(c_int), intent(in), value :: path_len
            integer(c_int), intent(out) :: event_type
            integer(c_int), intent(in), value :: timeout_ms
        end function fx_c_inotify_poll

        integer(c_int) function fx_c_inotify_close(fd) bind(C)
            import :: c_int
            integer(c_int), intent(in), value :: fd
        end function fx_c_inotify_close

    end interface

    public :: proc_exec, proc_exec_silent, proc_scan_dir
    public :: proc_file_read, proc_file_write
    public :: proc_tmpfile, proc_pid, proc_kill
    public :: proc_watch_init, proc_watch_add, proc_watch_rm
    public :: proc_watch_poll, proc_watch_close
    public :: proc_scan_dirs, proc_scan_files, proc_path_is_dir

contains

    subroutine proc_exec(argv, n_argv, result)
        character(len=*), intent(in) :: argv(:)
        integer, intent(in) :: n_argv
        type(proc_result_t), intent(out) :: result

        integer, parameter :: MAX_STDOUT = 4 * 1024 * 1024
        integer, parameter :: MAX_STDERR = 256 * 1024
        integer, parameter :: MAX_ARG = 4096

        character(kind=c_char), allocatable :: c_argv(:)
        character(kind=c_char), allocatable :: c_out(:)
        character(kind=c_char), allocatable :: c_err(:)
        integer(c_int) :: out_len, err_len
        integer :: i, j, alen, pos, total_len

        total_len = 0
        do i = 1, n_argv
            total_len = total_len + min(len_trim(argv(i)), MAX_ARG) + 1
        end do
        if (total_len == 0) total_len = 1

        allocate(c_argv(total_len))
        allocate(c_out(MAX_STDOUT))
        allocate(c_err(MAX_STDERR))

        pos = 1
        do i = 1, n_argv
            alen = min(len_trim(argv(i)), MAX_ARG)
            do j = 1, alen
                c_argv(pos) = char(iachar(argv(i)(j:j)), kind=c_char)
                pos = pos + 1
            end do
            c_argv(pos) = c_null_char
            pos = pos + 1
        end do

        out_len = int(MAX_STDOUT, c_int)
        err_len = int(MAX_STDERR, c_int)
        result%exit_code = int(fx_c_exec(c_argv, int(n_argv, c_int), &
            c_out, out_len, c_err, err_len))
        result%stdout_text = chars_to_string(c_out, int(out_len))
        result%stderr_text = chars_to_string(c_err, int(err_len))

        deallocate(c_argv, c_out, c_err)
    end subroutine proc_exec

    subroutine proc_exec_silent(argv, n_argv, exit_code)
        character(len=*), intent(in) :: argv(:)
        integer, intent(in) :: n_argv
        integer, intent(out) :: exit_code

        integer, parameter :: MAX_ARG = 4096
        character(kind=c_char), allocatable :: c_argv(:)
        integer :: i, j, alen, pos, total_len

        total_len = 0
        do i = 1, n_argv
            total_len = total_len + min(len_trim(argv(i)), MAX_ARG) + 1
        end do
        if (total_len == 0) total_len = 1

        allocate(c_argv(total_len))

        pos = 1
        do i = 1, n_argv
            alen = min(len_trim(argv(i)), MAX_ARG)
            do j = 1, alen
                c_argv(pos) = char(iachar(argv(i)(j:j)), kind=c_char)
                pos = pos + 1
            end do
            c_argv(pos) = c_null_char
            pos = pos + 1
        end do

        exit_code = int(fx_c_exec_silent(c_argv, int(n_argv, c_int)))
        deallocate(c_argv)
    end subroutine proc_exec_silent

    subroutine proc_scan_dir(root, extensions, n_ext, files, &
            n_files, max_files)
        !! Files below root with one of the extensions, in the order of their
        !! bytes. Links are followed; .git, build and node_modules are not
        !! searched.
        character(len=*), intent(in) :: root
        character(len=*), intent(in) :: extensions(:)
        integer, intent(in) :: n_ext
        character(len=512), intent(out) :: files(:)
        integer, intent(out) :: n_files
        integer, intent(in) :: max_files
        type(string_list_t) :: found
        integer, allocatable :: order(:)
        integer :: ierr, i

        call collect_sources(trim(root), extensions(1:n_ext), found, ierr)
        n_files = 0
        if (ierr /= 0) return
        call sorted_order(found, order)
        n_files = min(found%n, max_files)
        do i = 1, n_files
            files(i) = found%items(order(i))%s
        end do
    end subroutine proc_scan_dir

    recursive subroutine collect_sources(root, extensions, found, ierr)
        character(len=*), intent(in) :: root
        character(len=*), intent(in) :: extensions(:)
        type(string_list_t), intent(inout) :: found
        integer, intent(out) :: ierr
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i, dot

        ierr = 0
        call folder_list(root, names, kinds, status)
        if (status%code == STD_ERR_NOT_FOUND) return
        if (.not. status%ok()) then
            ierr = 1
            return
        end if
        do i = 1, names%n
            associate (name => names%items(i)%s)
                if (name == '.git' .or. name == 'build' .or. name == 'node_modules') cycle
                if (kinds(i) == KIND_LINK) then
                    call file_info(root//'/'//name, info, status)
                    if (.not. status%ok()) cycle
                    kinds(i) = info%kind
                end if
                if (kinds(i) == KIND_FOLDER) then
                    call collect_sources(root//'/'//name, extensions, found, ierr)
                    if (ierr /= 0) return
                else if (kinds(i) == KIND_FILE) then
                    dot = index(name, '.', back=.true.)
                    if (dot == 0) cycle
                    if (any(extensions == name(dot:))) call found%push(root//'/'//name)
                end if
            end associate
        end do
    end subroutine collect_sources

    subroutine sorted_order(list, order)
        !! Permutation that sorts the list by bytes (heap sort).
        type(string_list_t), intent(in) :: list
        integer, allocatable, intent(out) :: order(:)
        integer :: i, n, held

        n = list%n
        order = [(i, i = 1, n)]
        do i = n / 2, 1, -1
            call sift(i, n)
        end do
        do i = n, 2, -1
            held = order(1)
            order(1) = order(i)
            order(i) = held
            call sift(1, i - 1)
        end do
    contains
        subroutine sift(first, last)
            integer, intent(in) :: first, last
            integer :: parent, child, moved
            parent = first
            moved = order(parent)
            do
                child = 2 * parent
                if (child > last) exit
                if (child < last) then
                    if (llt(list%items(order(child))%s, list%items(order(child + 1))%s)) child = child + 1
                end if
                if (.not. llt(list%items(moved)%s, list%items(order(child))%s)) exit
                order(parent) = order(child)
                parent = child
            end do
            order(parent) = moved
        end subroutine sift
    end subroutine sorted_order


    subroutine proc_file_read(path, content, n_bytes, ierr)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: content
        integer, intent(out) :: n_bytes
        integer, intent(out) :: ierr
        type(status_t) :: status

        call file_read_all(trim(path), content, status)
        ierr = merge(0, 1, status%ok())
        n_bytes = len(content)
    end subroutine proc_file_read


    subroutine proc_file_write(path, content, n_bytes, ierr)
        !! Writes into the file itself, so that its other names and an open
        !! reader see the new content.
        character(len=*), intent(in) :: path
        character(len=*), intent(in) :: content
        integer, intent(in) :: n_bytes
        integer, intent(out) :: ierr
        type(file_t) :: file
        type(status_t) :: status, closing

        ierr = 1
        call file_open(file, trim(path), OPEN_WRITE, status, CREATE_OR_EMPTY)
        if (.not. status%ok()) return
        call file_write_at(file, 0_int64, content, int(n_bytes, int64), status)
        call file_close(file, closing)
        if (status%ok() .and. closing%ok()) ierr = 0
    end subroutine proc_file_write


    subroutine proc_tmpfile(prefix, path)
        !! A new empty file of this user alone. The path is empty on failure.
        character(len=*), intent(in) :: prefix
        character(len=:), allocatable, intent(out) :: path
        character(len=:), allocatable :: suffix, folder
        type(file_t) :: file
        type(status_t) :: status

        path = ''
        call random_name(suffix, status)
        if (.not. status%ok()) return
        path = trim(prefix)//suffix
        if (len_trim(prefix) == 0) then
            call folder_temporary(folder)
            path = folder//'/fx_'//suffix
        end if
        call file_open(file, path, OPEN_WRITE, status, MUST_CREATE, int(o'600'))
        if (.not. status%ok()) path = ''
        call file_close(file, status)
    end subroutine proc_tmpfile


    integer function proc_pid()
        proc_pid = system_process_id()
    end function proc_pid

    subroutine proc_kill(pid, signal, ierr)
        integer, intent(in) :: pid
        integer, intent(in) :: signal
        integer, intent(out) :: ierr
        ierr = int(fx_c_kill(int(pid, c_int), int(signal, c_int)))
    end subroutine proc_kill

    subroutine proc_watch_init(fd, ierr)
        integer, intent(out) :: fd
        integer, intent(out) :: ierr

        integer(c_int) :: c_fd

        c_fd = fx_c_inotify_init()
        fd = int(c_fd)
        if (fd >= 0) then
            ierr = 0
        else
            ierr = 1
        end if
    end subroutine proc_watch_init

    subroutine proc_watch_add(fd, path, mask, wd, ierr)
        integer, intent(in) :: fd
        character(len=*), intent(in) :: path
        integer, intent(in) :: mask
        integer, intent(out) :: wd
        integer, intent(out) :: ierr

        character(kind=c_char) :: c_path(PATH_MAX_LEN)
        integer(c_int) :: c_wd

        call to_c_string(path, c_path)
        c_wd = fx_c_inotify_add_watch(int(fd, c_int), c_path, &
            int(mask, c_int))
        wd = int(c_wd)
        if (wd >= 0) then
            ierr = 0
        else
            ierr = 1
        end if
    end subroutine proc_watch_add

    subroutine proc_watch_rm(fd, wd, ierr)
        integer, intent(in) :: fd
        integer, intent(in) :: wd
        integer, intent(out) :: ierr

        integer(c_int) :: c_status

        c_status = fx_c_inotify_rm_watch(int(fd, c_int), int(wd, c_int))
        if (c_status == 0_c_int) then
            ierr = 0
        else
            ierr = 1
        end if
    end subroutine proc_watch_rm

    subroutine proc_watch_poll(fd, path, event_type, timeout_ms, got_event, ierr)
        integer, intent(in) :: fd
        character(len=*), intent(out) :: path
        integer, intent(out) :: event_type
        integer, intent(in) :: timeout_ms
        logical, intent(out) :: got_event
        integer, intent(out) :: ierr

        character(kind=c_char) :: c_path(PATH_MAX_LEN)
        integer(c_int) :: c_event_type
        integer(c_int) :: c_got

        ierr = 0
        path = ''
        event_type = 0
        c_event_type = 0_c_int
        c_got = fx_c_inotify_poll(int(fd, c_int), c_path, &
            int(PATH_MAX_LEN, c_int), c_event_type, &
            int(timeout_ms, c_int))
        if (c_got < 0_c_int) ierr = 1
        got_event = (c_got > 0_c_int)
        if (got_event) then
            path = c_string_from_chars(c_path)
            event_type = int(c_event_type)
        end if
    end subroutine proc_watch_poll

    subroutine proc_watch_close(fd, ierr)
        integer, intent(in) :: fd
        integer, intent(out) :: ierr

        integer(c_int) :: c_status

        c_status = fx_c_inotify_close(int(fd, c_int))
        if (c_status == 0_c_int) then
            ierr = 0
        else
            ierr = 1
        end if
    end subroutine proc_watch_close

    subroutine proc_scan_dirs(root, dirs, n_dirs, ierr)
        !! root and all folders below it, each before its content. A link to a
        !! folder is listed but not entered.
        character(len=*), intent(in) :: root
        character(len=:), allocatable, intent(out) :: dirs(:)
        integer, intent(out) :: n_dirs
        integer, intent(out) :: ierr
        type(string_list_t) :: found

        call collect_tree(trim(root), .true., found, ierr)
        call to_array(found, dirs, n_dirs, ierr)
    end subroutine proc_scan_dirs


    subroutine proc_scan_files(root, files, n_files, ierr)
        !! All names below root that are not folders, or root itself if it is
        !! none. Links to folders are left out.
        character(len=*), intent(in) :: root
        character(len=:), allocatable, intent(out) :: files(:)
        integer, intent(out) :: n_files
        integer, intent(out) :: ierr
        type(string_list_t) :: found

        call collect_tree(trim(root), .false., found, ierr)
        call to_array(found, files, n_files, ierr)
    end subroutine proc_scan_files

    recursive subroutine collect_tree(path, folders, found, ierr, listed)
        !! `listed` is the kind that the folder above gave for path.
        character(len=*), intent(in) :: path
        logical, intent(in) :: folders
        type(string_list_t), intent(inout) :: found
        integer, intent(out) :: ierr
        integer, intent(in), optional :: listed
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i, kind
        logical :: link

        ierr = 1
        if (present(listed)) then
            kind = listed
        else
            call file_info(path, info, status, follow=.false.)
            if (.not. status%ok()) return
            kind = info%kind
        end if
        link = kind == KIND_LINK
        if (link) then
            call file_info(path, info, status)
            if (.not. status%ok()) return
            kind = info%kind
        end if
        if (kind /= KIND_FOLDER) then
            if (folders .and. .not. present(listed)) return
            if (.not. folders) call found%push(path)
            ierr = 0
            return
        end if
        if (folders) call found%push(path)
        if (.not. link) then
            call folder_list(path, names, kinds, status)
            if (.not. status%ok()) return
            do i = 1, names%n
                if (path(len(path):) == '/') then
                    call collect_tree(path//names%items(i)%s, folders, found, ierr, kinds(i))
                else
                    call collect_tree(path//'/'//names%items(i)%s, folders, found, ierr, kinds(i))
                end if
                if (ierr /= 0) return
            end do
        end if
        ierr = 0
    end subroutine collect_tree

    subroutine to_array(list, array, n, ierr)
        type(string_list_t), intent(in) :: list
        character(len=:), allocatable, intent(out) :: array(:)
        integer, intent(out) :: n
        integer, intent(in) :: ierr
        integer :: i

        n = 0
        if (ierr == 0) n = list%n
        allocate (character(len=PATH_MAX_LEN) :: array(n))
        do i = 1, n
            array(i) = list%items(i)%s
        end do
    end subroutine to_array


    logical function proc_path_is_dir(path)
        character(len=*), intent(in) :: path

        proc_path_is_dir = folder_exists(trim(path))
    end function proc_path_is_dir


    ! Convert n bytes from c_char array to Fortran string (no null-terminator search)
    function chars_to_string(chars, n) result(text)
        character(kind=c_char), intent(in) :: chars(:)
        integer, intent(in) :: n
        character(len=:), allocatable :: text
        integer :: i

        allocate(character(len=max(n, 0)) :: text)
        do i = 1, n
            text(i:i) = char(iachar(chars(i)))
        end do
    end function chars_to_string

    subroutine to_c_string(text, c_text)
        character(len=*), intent(in) :: text
        character(kind=c_char), intent(out) :: c_text(:)

        integer :: i, n

        c_text = c_null_char
        n = min(len_trim(text), size(c_text) - 1)
        do i = 1, n
            c_text(i) = char(iachar(text(i:i)), kind=c_char)
        end do
        c_text(n + 1) = c_null_char
    end subroutine to_c_string

    function c_string_from_chars(chars) result(text)
        character(kind=c_char), intent(in) :: chars(:)
        character(len=size(chars)) :: text
        integer :: n
        integer :: i

        n = 0
        do i = 1, size(chars)
            if (chars(i) == c_null_char) exit
            n = n + 1
        end do

        text = ''
        do i = 1, n
            text(i:i) = char(iachar(chars(i)))
        end do
    end function c_string_from_chars

end module fx_proc
