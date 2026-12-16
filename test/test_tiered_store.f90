program test_tiered_store
    !! RAM-first tiering: a new result stays in RAM, a probe writes nothing to
    !! disk, a restore proves reuse and persists the result, and after losing
    !! the RAM tier a disk hit is served and copied back into RAM.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_suite_summary, test_suite_exit
    use fx_proc, only: proc_pid
    use fx_test_fs, only: fx_test_mkdir_p, fx_test_remove_tree, fx_test_temp_root
    use fx_immutable_store, only: immutable_tree_entry_t
    use fx_action_result_store, only: action_result_store_t, &
        action_result_store_init, action_result_publish_files, &
        action_result_lookup, action_result_evict, action_result_evict_stats_t, &
        ACTION_RESULT_OK
    use fx_tiered_store, only: tiered_read_store, tiered_write_store, &
        tiered_key, tiered_flush, TIER_RAM, TIER_DISK, TIER_NONE
    implicit none

    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C, name='setenv')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function setenv
    end interface

    type(test_suite_t) :: suite
    type(action_result_store_t) :: store, disk
    type(immutable_tree_entry_t) :: entry(1)
    type(immutable_tree_entry_t), allocatable :: found(:)
    character(len=512, kind=c_char) :: scratch
    character(len=512) :: root, disk_root, ram_root, source(1)
    character(len=64) :: result_id
    integer :: ierr, tier, unit, end_path

    call test_suite_init(suite, 'fx_tiered_store')
    scratch = c_null_char
    ierr = fx_test_temp_root(scratch, 512)
    end_path = index(scratch, c_null_char)
    write (root, '(a,i0)') scratch(1:end_path - 1)//'/fx-tiered-', proc_pid()
    disk_root = trim(root)//'/disk'
    ram_root = trim(root)//'/ram'
    ierr = fx_test_mkdir_p(trim(root))
    ierr = setenv('FX_CACHE_RAM_DIR'//c_null_char, trim(ram_root)//c_null_char, 1_c_int)
    ierr = setenv('FX_CACHE_RAM_MAX_SIZE'//c_null_char, '64M'//c_null_char, 1_c_int)

    source(1) = trim(root)//'/object.o'
    open (newunit=unit, file=trim(source(1)), status='replace', action='write')
    write (unit, '(a)') 'object bytes'
    close (unit)
    entry(1)%path = 'object.o'
    entry(1)%role = 'object'
    entry(1)%mode = 420

    call tiered_write_store(trim(disk_root), store, ierr)
    call test_assert_equal_int(suite, 0, ierr, 'the write store opens')
    call action_result_publish_files(store, tiered_key(trim(disk_root), store, 'key-1'), &
        source, entry, result_id, ierr)
    call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, 'a result publishes')
    call test_assert(suite, on_disk() .eqv. .false., 'a new result stays in RAM')

    call tiered_read_store(trim(disk_root), 'key-1', .false., store, tier, ierr)
    call test_assert_equal_int(suite, TIER_RAM, tier, 'a probe finds the RAM tier')
    call test_assert(suite, on_disk() .eqv. .false., 'a probe writes nothing to disk')

    call tiered_read_store(trim(disk_root), 'key-1', .true., store, tier, ierr)
    call test_assert_equal_int(suite, TIER_RAM, tier, 'a restore is served from RAM')
    call test_assert(suite, .not. on_disk(), 'a reused result is queued, not written')
    call tiered_flush()
    call test_assert(suite, on_disk(), 'a flush persists the reused result to disk')

    ierr = fx_test_remove_tree(trim(ram_root))
    call tiered_read_store(trim(disk_root), 'key-1', .true., store, tier, ierr)
    call test_assert_equal_int(suite, TIER_DISK, tier, &
        'after losing RAM the disk tier serves the result')
    call tiered_read_store(trim(disk_root), 'key-1', .false., store, tier, ierr)
    call test_assert_equal_int(suite, TIER_RAM, tier, 'a disk hit is copied into RAM')

    call tiered_read_store(trim(disk_root), 'key-2', .true., store, tier, ierr)
    call test_assert_equal_int(suite, TIER_NONE, tier, 'an unknown key misses')

    call test_scan_resistance()
    call test_flush_keeps_deleted_store_deleted()
    call test_flush_leaves_foreign_queues()

    ierr = fx_test_remove_tree(trim(root))
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine test_flush_leaves_foreign_queues()
        !! A flush writes only what this process queued. Results queued by
        !! another process, or in the shared queue of an older fx, stay in RAM:
        !! writing them would touch stores this process never opened.
        type(action_result_store_t) :: foreign_ram, foreign_disk
        type(immutable_tree_entry_t), allocatable :: hits(:)
        character(len=512) :: foreign_root
        integer :: queue_unit

        foreign_root = trim(root)//'/foreign/store'
        call tiered_write_store(trim(foreign_root), foreign_ram, ierr)
        call action_result_publish_files(foreign_ram, &
            tiered_key(trim(foreign_root), foreign_ram, 'shared'), source, entry, &
            result_id, ierr)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, &
            'the foreign result is in RAM')
        open (newunit=queue_unit, file=trim(ram_root)//'/.fx-persist-queue.1-1', &
            status='replace', action='write')
        write (queue_unit, '(a)') trim(foreign_root)//achar(9)//'shared'
        close (queue_unit)
        open (newunit=queue_unit, file=trim(ram_root)//'/.fx-persist-queue', &
            status='replace', action='write')
        write (queue_unit, '(a)') trim(foreign_root)//achar(9)//'shared'
        close (queue_unit)
        call tiered_flush()
        call action_result_store_init(foreign_disk, trim(foreign_root), ierr)
        call action_result_lookup(foreign_disk, 'shared', hits, result_id, ierr)
        call test_assert(suite, ierr /= ACTION_RESULT_OK, &
            'a flush leaves the queues of other processes alone')
    end subroutine test_flush_leaves_foreign_queues

    subroutine test_flush_keeps_deleted_store_deleted()
        !! A result queued for a disk store that is deleted before the flush
        !! (a removed cache directory) must not bring that store back.
        type(action_result_store_t) :: ram
        character(len=512) :: gone_root
        logical :: exists

        gone_root = trim(root)//'/gone/store'
        call tiered_write_store(trim(gone_root), ram, ierr)
        call action_result_publish_files(ram, tiered_key(trim(gone_root), ram, 'gone'), &
            source, entry, result_id, ierr)
        call tiered_read_store(trim(gone_root), 'gone', .true., ram, tier, ierr)
        call test_assert_equal_int(suite, TIER_RAM, tier, 'the reused result is queued')
        ierr = fx_test_remove_tree(trim(root)//'/gone')
        call tiered_flush()
        inquire (file=trim(root)//'/gone/.', exist=exists)
        call test_assert(suite, .not. exists, &
            'a flush does not recreate a deleted disk store')
    end subroutine test_flush_keeps_deleted_store_deleted

    subroutine test_scan_resistance()
        !! One reused (hot) result and many newer one-off results over the cap,
        !! all older than the grace period: eviction drops the one-off results
        !! and keeps the hot one although it is the least recently used.
        type(action_result_store_t) :: ram
        type(action_result_evict_stats_t) :: stats
        character(len=32) :: name
        integer :: i, n_kept

        ierr = fx_test_remove_tree(trim(ram_root))
        call tiered_write_store(trim(disk_root), store, ierr)
        call publish_payload(store, 'hot', 1)
        call tiered_read_store(trim(disk_root), 'hot', .true., ram, tier, ierr)
        call age_all(ram, 7200_c_long_long)
        do i = 1, 8
            write (name, '(a,i0)') 'scan-', i
            call publish_payload(store, trim(name), i + 1)
        end do
        call age_all(ram, 4000_c_long_long)
        call action_result_evict(ram, stats, ierr, max_bytes=40000_int64)
        call test_assert_equal_int(suite, 0, ierr, 'eviction runs')
        call tiered_read_store(trim(disk_root), 'hot', .false., ram, tier, ierr)
        call test_assert_equal_int(suite, TIER_RAM, tier, &
            'a hot result survives a scan of one-off results')
        ! The one-off results share one age, so which of them go first is open.
        n_kept = 0
        do i = 1, 8
            write (name, '(a,i0)') 'scan-', i
            call tiered_read_store(trim(disk_root), trim(name), .false., ram, tier, ierr)
            if (tier == TIER_RAM) n_kept = n_kept + 1
        end do
        call test_assert(suite, n_kept < 8, 'one-off results are evicted first')
    end subroutine test_scan_resistance

    subroutine publish_payload(target, key, seed)
        type(action_result_store_t), intent(in) :: target
        character(len=*), intent(in) :: key
        integer, intent(in) :: seed
        character(len=8192) :: bytes
        integer :: j

        do j = 1, len(bytes)
            bytes(j:j) = achar(33 + mod(j * 7 + seed * 13 + j / 97, 90))
        end do
        open (newunit=unit, file=trim(source(1)), status='replace', access='stream', &
            form='unformatted')
        write (unit) bytes
        close (unit)
        call action_result_publish_files(target, tiered_key(trim(disk_root), target, &
            key), source, entry, result_id, ierr)
    end subroutine publish_payload

    subroutine age_all(target, seconds)
        !! Make every record and object of the RAM store look `seconds` old.
        type(action_result_store_t), intent(in) :: target
        integer(c_long_long), intent(in) :: seconds
        integer :: status
        ! touch -t with GNU date -d @N or BSD date -r N: both coreutils and macOS.
        status = run_sh('t=$(( $(date +%s) - '//trim(itoa(int(seconds)))//' )); '// &
            'stamp=$(date -d @$t +%Y%m%d%H%M.%S 2>/dev/null || date -r $t +%Y%m%d%H%M.%S); '// &
            'find '''//target%root_dir//''' -type f ! -name ''*.hot'' -exec touch -t $stamp {} +')
    end subroutine age_all

    integer function run_sh(command) result(status)
        character(len=*), intent(in) :: command
        call execute_command_line(command, exitstat=status)
    end function run_sh

    function itoa(n) result(text)
        integer, intent(in) :: n
        character(len=16) :: text
        write (text, '(i0)') n
    end function itoa

    logical function on_disk()
        integer :: status

        call action_result_store_init(disk, trim(disk_root), status)
        on_disk = .false.
        if (status /= 0) return
        call action_result_lookup(disk, 'key-1', found, result_id, status)
        on_disk = status == ACTION_RESULT_OK
    end function on_disk

end program test_tiered_store
