module fx_cache_fs
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_t, file_info_t, file_info, file_open, file_close, &
        file_read_at, file_remove, folder_create, folder_remove, name_rename, &
        system_process_id, time_now, KIND_FOLDER, OPEN_READ
    use fx_path, only: path_basename, path_dirname, path_join
    use fx_proc, only: proc_scan_dirs, proc_scan_files
    implicit none
    private

    integer, parameter, public :: CACHE_PATH_LEN = 512
    integer, parameter :: CACHE_COPY_BLOCK = 65536
    integer(int64), parameter :: CACHE_TMP_AGE_SEC = 3600_int64
    integer(int64), parameter :: SECOND = 1000000000_int64
    integer(int64), parameter :: CACHE_MB_BYTES = 1048576_int64

    ! Process-wide temp-name counter. PID makes temp names unique across
    ! concurrent processes; this counter makes them unique across threads and
    ! repeated calls within one process. Incremented atomically so the parallel
    ! test/build loop never aliases two writers onto the same temp file.
    integer(int64) :: g_temp_counter = 0_int64

    type, public :: cache_t
        character(len=CACHE_PATH_LEN) :: root_dir = ' '
        logical :: initialized = .false.
        integer :: temp_seq = 0
    end type cache_t

    type, public :: cache_entry_t
        character(len=64) :: key = ' '
        character(len=512) :: path = ' '
        integer(int64) :: size_bytes = 0_int64
        integer(int64) :: timestamp = 0_int64
    end type cache_entry_t

    public :: cache_ready, cache_prefix_path, cache_entry_path, cache_temp_path
    public :: cache_ensure_dir, cache_rename, cache_unlink, cache_rmdir
    public :: cache_file_stat, cache_file_fingerprint, cache_is_temp_name
    public :: cache_collect_entries, cache_sort_entries, cache_clean_empty_dirs
    public :: cache_copy_file, cache_write_bytes_file, cache_read_bytes_file

contains

    logical function cache_ready(c) result(ready)
        type(cache_t), intent(in) :: c

        ready = c%initialized .and. len_trim(c%root_dir) > 0
    end function cache_ready

    pure function cache_prefix(key) result(prefix)
        character(len=*), intent(in) :: key
        character(len=:), allocatable :: prefix

        if (len_trim(key) < 2) then
            prefix = ''
        else
            prefix = key(1:2)
        end if
    end function cache_prefix

    function cache_prefix_path(c, key) result(path)
        type(cache_t), intent(in) :: c
        character(len=*), intent(in) :: key
        character(len=:), allocatable :: path
        character(len=:), allocatable :: prefix

        prefix = cache_prefix(trim(key))
        if (len_trim(prefix) == 0) then
            path = ''
        else
            path = path_join(trim(c%root_dir), prefix)
        end if
    end function cache_prefix_path

    subroutine cache_entry_path(c, key, path)
        !! Build the on-disk entry path into a caller-provided fixed-length
        !! buffer. Deliberately avoids deferred-length allocatable results:
        !! gfortran miscompiles allocatable character function results inside
        !! OpenMP regions (the descriptor length outruns its buffer), and
        !! cache_has/cache_restore_bytes run from parallel cache_lookup. The
        !! root dir is normalized (no trailing slash) at cache_init, so a plain
        !! root/prefix/key join reproduces path_join's result here.
        type(cache_t), intent(in) :: c
        character(len=*), intent(in) :: key
        character(len=*), intent(out) :: path

        integer :: kn

        path = ''
        kn = len_trim(key)
        if (kn < 2) return
        path = trim(c%root_dir)//'/'//key(1:2)//'/'//key(1:kn)
    end subroutine cache_entry_path

    subroutine cache_temp_path(c, key, path)
        type(cache_t), intent(in) :: c
        character(len=*), intent(in) :: key
        character(len=:), allocatable, intent(out) :: path

        character(len=:), allocatable :: prefix_path
        character(len=32) :: seq_text
        character(len=32) :: time_text
        character(len=32) :: pid_text
        character(len=32) :: ctr_text
        integer :: clock
        integer(int64) :: now_sec
        integer(int64) :: ctr

        now_sec = time_now() / SECOND
        call system_clock(clock)
        !$omp atomic capture
        g_temp_counter = g_temp_counter + 1_int64
        ctr = g_temp_counter
        !$omp end atomic
        write(seq_text, '(I0)') clock
        write(time_text, '(I0)') now_sec
        write(pid_text, '(I0)') system_process_id()
        write(ctr_text, '(I0)') ctr

        ! .tmp.<pid>.<unix_sec>.<system_clock>.<counter> -- unique per writer.
        ! Content-addressed final paths can still collide across processes, but
        ! identical content makes the atomic rename idempotent and safe.
        prefix_path = cache_prefix_path(c, key)
        path = path_join(prefix_path, '.tmp.' // trim(pid_text) // '.' // &
            trim(time_text) // '.' // trim(seq_text) // '.' // &
            trim(ctr_text))
    end subroutine cache_temp_path

    subroutine cache_ensure_dir(path, ierr)
        character(len=*), intent(in) :: path
        integer, intent(out) :: ierr
        type(status_t) :: status

        call folder_create(trim(path), status, parents=.true.)
        ierr = merge(0, 1, status%ok())
    end subroutine cache_ensure_dir

    subroutine cache_rename(src, dst, ierr)
        character(len=*), intent(in) :: src
        character(len=*), intent(in) :: dst
        integer, intent(out) :: ierr
        type(status_t) :: status

        call name_rename(trim(src), trim(dst), status)
        ierr = merge(0, 1, status%ok())
    end subroutine cache_rename

    subroutine cache_unlink(path, ierr)
        character(len=*), intent(in) :: path
        integer, intent(out) :: ierr
        type(status_t) :: status

        call file_remove(trim(path), status)
        ierr = merge(0, 1, status%ok() .or. status%code == STD_ERR_NOT_FOUND)
    end subroutine cache_unlink

    subroutine cache_rmdir(path, ierr)
        character(len=*), intent(in) :: path
        integer, intent(out) :: ierr
        type(status_t) :: status

        call folder_remove(trim(path), status)
        ierr = merge(0, 1, status%ok() .or. status%code == STD_ERR_NOT_FOUND)
    end subroutine cache_rmdir

    subroutine cache_file_stat(path, size_bytes, mtime, ierr)
        !! Byte size and mtime in seconds.
        character(len=*), intent(in) :: path
        integer(int64), intent(out) :: size_bytes
        integer(int64), intent(out) :: mtime
        integer, intent(out) :: ierr

        call cache_file_fingerprint(path, size_bytes, mtime, ierr)
        mtime = (mtime - modulo(mtime, SECOND)) / SECOND
    end subroutine cache_file_stat

    subroutine cache_file_fingerprint(path, size_bytes, mtime_ns, ierr)
        !! Byte size and nanosecond mtime of path. Finer than cache_file_stat's
        !! second-resolution mtime: used to fingerprint linked binaries so an
        !! output rewritten within the same wall-clock second is still detected.
        character(len=*), intent(in) :: path
        integer(int64), intent(out) :: size_bytes
        integer(int64), intent(out) :: mtime_ns
        integer, intent(out) :: ierr
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(path), info, status)
        size_bytes = info%size
        mtime_ns = info%modified
        ierr = merge(0, 1, status%ok())
    end subroutine cache_file_fingerprint

    logical function cache_is_temp_name(name)
        character(len=*), intent(in) :: name

        cache_is_temp_name = index(trim(name), '.tmp.') == 1
    end function cache_is_temp_name

    subroutine cache_collect_entries(c, entries, n_entries, total_size_bytes, &
            n_temp_evicted, prune_temp)
        type(cache_t), intent(in) :: c
        type(cache_entry_t), allocatable, intent(out) :: entries(:)
        integer, intent(out) :: n_entries
        integer(int64), intent(out) :: total_size_bytes
        integer, intent(out) :: n_temp_evicted
        logical, intent(in) :: prune_temp

        character(len=:), allocatable :: files(:)
        integer :: n_files
        integer :: i
        integer :: ierr
        integer(int64) :: size_bytes
        integer(int64) :: mtime
        integer(int64) :: now_sec
        integer(int64) :: age
        character(len=:), allocatable :: base

        n_entries = 0
        total_size_bytes = 0_int64
        n_temp_evicted = 0

        call proc_scan_files(trim(c%root_dir), files, n_files, ierr)
        if (ierr /= 0) then
            allocate(entries(0))
            return
        end if

        allocate(entries(max(n_files, 0)))
        if (n_files == 0) return

        now_sec = time_now() / SECOND
        do i = 1, n_files
            base = path_basename(trim(files(i)))
            if (cache_is_temp_name(base)) then
                call cache_file_stat(trim(files(i)), size_bytes, mtime, ierr)
                if (ierr == 0 .and. prune_temp) then
                    age = now_sec - mtime
                    if (age > CACHE_TMP_AGE_SEC) then
                        call cache_unlink(trim(files(i)), ierr)
                        if (ierr == 0) n_temp_evicted = n_temp_evicted + 1
                    end if
                end if
            else
                call cache_file_stat(trim(files(i)), size_bytes, mtime, ierr)
                if (ierr /= 0) cycle
                n_entries = n_entries + 1
                entries(n_entries)%key = path_basename(trim(files(i)))
                entries(n_entries)%path = trim(files(i))
                entries(n_entries)%size_bytes = size_bytes
                entries(n_entries)%timestamp = mtime
                total_size_bytes = total_size_bytes + size_bytes
            end if
        end do

        if (allocated(files)) deallocate(files)
    end subroutine cache_collect_entries

    subroutine cache_sort_entries(entries, n_entries)
        type(cache_entry_t), intent(inout) :: entries(:)
        integer, intent(in) :: n_entries
        integer :: i
        integer :: j
        type(cache_entry_t) :: current

        do i = 2, n_entries
            current = entries(i)
            j = i - 1
            do while (j >= 1 .and. entries(j)%timestamp > current%timestamp)
                entries(j + 1) = entries(j)
                j = j - 1
            end do
            entries(j + 1) = current
        end do
    end subroutine cache_sort_entries

    subroutine cache_clean_empty_dirs(c)
        type(cache_t), intent(in) :: c

        character(len=:), allocatable :: dirs(:)
        integer :: n_dirs
        integer :: i
        integer :: ierr

        call proc_scan_dirs(trim(c%root_dir), dirs, n_dirs, ierr)
        if (ierr /= 0) then
            if (allocated(dirs)) deallocate(dirs)
            return
        end if

        do i = 1, n_dirs
            if (trim(dirs(i)) == trim(c%root_dir)) cycle
            call cache_rmdir(trim(dirs(i)), ierr)
        end do

        if (allocated(dirs)) deallocate(dirs)
    end subroutine cache_clean_empty_dirs

    subroutine cache_copy_file(source_path, dest_path, ierr)
        character(len=*), intent(in) :: source_path
        character(len=*), intent(in) :: dest_path
        integer, intent(out) :: ierr

        character(len=1), allocatable :: buffer(:)
        integer :: src_unit
        integer :: dst_unit
        integer :: ios
        integer :: chunk
        integer :: cleanup_ierr
        integer(int64) :: remaining
        integer(int64) :: source_size
        logical :: exists

        ierr = 0
        inquire(file=trim(source_path), exist=exists, size=source_size)
        if (.not. exists) then
            ierr = 1
            return
        end if

        call cache_ensure_dir(path_dirname(dest_path), ierr)
        if (ierr /= 0) return

        open(newunit=src_unit, file=trim(source_path), access='stream', &
            form='unformatted', status='old', action='read', iostat=ios)
        if (ios /= 0) then
            ierr = 1
            return
        end if

        open(newunit=dst_unit, file=trim(dest_path), access='stream', &
            form='unformatted', status='replace', action='write', &
            iostat=ios)
        if (ios /= 0) then
            close(src_unit)
            ierr = 1
            return
        end if

        allocate(buffer(CACHE_COPY_BLOCK))
        remaining = source_size
        do while (remaining > 0_int64)
            chunk = int(min(int(CACHE_COPY_BLOCK, int64), remaining))
            read(src_unit, iostat=ios) buffer(1:chunk)
            if (ios /= 0) then
                ierr = 1
                exit
            end if
            write(dst_unit, iostat=ios) buffer(1:chunk)
            if (ios /= 0) then
                ierr = 1
                exit
            end if
            remaining = remaining - int(chunk, int64)
        end do

        deallocate(buffer)
        close(src_unit)
        close(dst_unit)

        if (ierr /= 0) call cache_unlink(dest_path, cleanup_ierr)
    end subroutine cache_copy_file

    subroutine cache_write_bytes_file(path, data, n_bytes, ierr)
        character(len=*), intent(in) :: path
        integer, intent(in) :: n_bytes
        character(len=1), intent(in) :: data(n_bytes)
        integer, intent(out) :: ierr

        integer :: unit
        integer :: ios
        integer :: cleanup_ierr

        ierr = 0
        call cache_ensure_dir(path_dirname(path), ierr)
        if (ierr /= 0) return

        open(newunit=unit, file=trim(path), access='stream', &
            form='unformatted', status='replace', action='write', &
            iostat=ios)
        if (ios /= 0) then
            ierr = 1
            return
        end if

        if (n_bytes > 0) then
            write(unit, iostat=ios) data(1:n_bytes)
        end if
        close(unit)
        if (ios /= 0) then
            ierr = 1
            call cache_unlink(path, cleanup_ierr)
        end if
    end subroutine cache_write_bytes_file

    subroutine cache_read_bytes_file(path, data, n_bytes, ierr)
        character(len=*), intent(in) :: path
        character(len=1), contiguous, intent(out) :: data(:)
        integer, intent(out) :: n_bytes
        integer, intent(out) :: ierr

        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status, closing
        integer(int64) :: got

        ! Not a Fortran open: Fortran forbids connecting one file to two units,
        ! so concurrent opens of one entry from the parallel cache_lookup would
        ! fail spuriously.
        ierr = 1
        n_bytes = 0
        call file_open(file, trim(path), OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        if (status%ok() .and. info%kind /= KIND_FOLDER .and. info%size <= size(data)) then
            call file_read_at(file, 0_int64, data, info%size, got, status)
            if (status%ok()) then
                n_bytes = int(got)
                ierr = 0
            end if
        end if
        call file_close(file, closing)
    end subroutine cache_read_bytes_file

end module fx_cache_fs
