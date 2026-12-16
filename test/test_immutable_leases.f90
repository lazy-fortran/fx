program test_immutable_leases
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_assert_equal_str, test_suite_summary, &
        test_suite_exit
    use fx_immutable_store, only: immutable_store_t, immutable_lease_t, &
        IMMUTABLE_OK, IMMUTABLE_INVALID, IMMUTABLE_IO_ERROR, &
        IMMUTABLE_MISSING, immutable_store_init, &
        immutable_store_put_blob, &
        immutable_store_blob_path, immutable_store_root_set, &
        immutable_store_reason_release, &
        immutable_store_publication_lease_acquire, &
        immutable_store_publication_commit, immutable_store_read_lease_acquire, &
        immutable_store_lease_release, immutable_store_hash_file, &
        immutable_store_graph_read_lease_acquire
    use fx_proc, only: proc_pid
    use fx_test_process, only: test_process_spawn, test_process_wait_once, &
        test_process_signal, test_process_clock_ms, test_process_sleep_ms
    use fx_test_fs, only: fx_test_rename, fx_test_remove_tree, fx_test_mkdir_p
    use fx_immutable_gc, only: immutable_store_collect
    implicit none

    type(test_suite_t) :: suite
    type(immutable_store_t) :: store
    type(immutable_store_t) :: cold_stores(8)
    type(immutable_lease_t) :: publication, reader
    character(len=512) :: root, source, executable, marker, argument
    character(len=512) :: child_args(5)
    character(len=64) :: object_id, ids(1)
    character(len=8) :: kinds(1) = ['blob    ']
    character(len=1) :: bytes(8) = ['l', 'e', 'a', 's', 'e', 's', '!', char(10)]
    integer(kind=8) :: epoch1, epoch2, epoch3
    integer(kind=8) :: concurrent_epochs(8)
    integer :: ierr, status, child_pid, thread_errors(8), thread_id
    character(len=32) :: thread_owner, thread_start
    character(len=512) :: cold_root, scratch_root
    character(len=512) :: orphan_snapshot, retained_metadata_file
    logical :: exists, completed, child_exited
    integer :: fixture_unit

    call get_command_argument(1, argument)
    if (trim(argument) == '--barrier-worker') then
        call barrier_worker()
        stop 0
    end if
    if (trim(argument) == '--crash-worker') then
        call crash_worker()
        stop 0
    end if
    call test_suite_init(suite, 'fx_immutable_leases')
    call get_environment_variable('TMPDIR', scratch_root, status=ierr)
    if (ierr /= 0 .or. len_trim(scratch_root) == 0) scratch_root = '/var/tmp'
    write(root, '(A,A,I0)') trim(scratch_root), '/fx_leases_', proc_pid()
    call immutable_store_init(store, trim(root), ierr)
    if (ierr /= IMMUTABLE_OK) write (*, '(A,I0,2A)') &
        'lease init error=', ierr, ' root=', trim(root)
    if (ierr == IMMUTABLE_OK) then
        if (store%root_dir /= trim(root)) &
            write (*, '(2A)') 'resolved lease root=', store%root_dir
    end if
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'lease store initializes')
    call test_nonstore_root()
    source = trim(root)//'/source'
    call write_bytes(trim(source), bytes, ierr)
    call immutable_store_put_blob(store, trim(source), object_id, ierr)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'lease fixture blob publishes')
    ids(1) = object_id

    do thread_id = 1, 8
        write(cold_root, '(A,A,I0,A,I0)') trim(scratch_root), '/fx_leases_cold_', &
            proc_pid(), '_', thread_id
        call immutable_store_init(cold_stores(thread_id), trim(cold_root), ierr)
        call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, &
            'concurrent cache root initializes')
    end do
    !$omp parallel do num_threads(8) private(thread_owner, thread_start, ierr, epoch1)
    do thread_id = 1, 8
        write(thread_owner, '(A,I0)') 'cold_owner_', thread_id
        write(thread_start, '(A,I0)') 'cold_start_', thread_id
        call immutable_store_root_set(cold_stores(thread_id), trim(thread_owner), &
            trim(thread_start), 'result', kinds, ids, ierr, epoch1)
        thread_errors(thread_id) = ierr
        concurrent_epochs(thread_id) = epoch1
    end do
    !$omp end parallel do
    do thread_id = 1, 8
        call test_assert_equal_int(suite, IMMUTABLE_OK, thread_errors(thread_id), &
            'concurrent cold-cache root registers')
    end do
    call immutable_store_root_set(store, 'owner_a', 'start_1', 'result', &
        kinds, ids, ierr, epoch1)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'root owner A registers')
    orphan_snapshot = trim(root)//'/.fx-metadata/.leases.999999.999999.1'
    retained_metadata_file = trim(root)//'/.fx-metadata/.leases.keep'
    open(newunit=fixture_unit, file=trim(orphan_snapshot), status='replace', &
        action='write', iostat=ierr)
    call test_assert_equal_int(suite, 0, ierr, 'orphan snapshot fixture opens')
    if (ierr == 0) then
        write(fixture_unit, '(A)', iostat=ierr) 'orphan snapshot bytes'
        close(fixture_unit)
    end if
    call test_assert_equal_int(suite, 0, ierr, 'orphan snapshot fixture is written')
    open(newunit=fixture_unit, file=trim(retained_metadata_file), &
        status='replace', action='write', iostat=ierr)
    call test_assert_equal_int(suite, 0, ierr, 'nonmatching metadata fixture opens')
    if (ierr == 0) then
        write(fixture_unit, '(A)', iostat=ierr) 'retain these bytes'
        close(fixture_unit)
    end if
    call test_assert_equal_int(suite, 0, ierr, &
        'nonmatching metadata fixture is written')
    call immutable_store_root_set(store, 'owner_a', 'start_1', 'result', &
        kinds, ids, ierr, epoch2)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'equal root publication succeeds')
    call test_assert(suite, epoch1 == epoch2, 'equal root publication is idempotent')
    inquire(file=trim(orphan_snapshot), exist=exists)
    call test_assert(suite, .not. exists, 'orphan snapshot temp is collected')
    inquire(file=trim(retained_metadata_file), exist=exists)
    call test_assert(suite, exists, 'nonmatching metadata file is retained')
    call assert_metadata_has(suite, trim(root)//'/.fx-metadata/leases', &
        'R||owner_a|start_1|result|blob|'//trim(object_id), &
        'orphan cleanup preserves the current lease snapshot')
    call immutable_store_root_set(store, 'owner_b', 'start_2', 'result', &
        kinds, ids, ierr, epoch2)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'root owner B registers')
    call immutable_store_reason_release(store, 'owner_a', 'stale_start', 'result', &
        ierr, epoch3)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'stale release is harmless')
    call test_assert(suite, epoch2 == epoch3, 'stale owner identity changes no roots')
    call immutable_store_reason_release(store, 'owner_a', 'start_1', 'result', &
        ierr, epoch3)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'owner A releases its reason')
    call test_assert(suite, epoch3 > epoch2, 'root release advances the epoch')
    call assert_metadata_has(suite, trim(root)//'/.fx-metadata/leases', &
        'R||owner_b|start_2|result|blob|'//trim(object_id), &
        'owner B root remains after A release')
    call test_legacy_rows_dropped()

    call immutable_store_publication_lease_acquire(store, 'owner_c', 'start_3', &
        'publish', kinds, ids, publication, ierr, epoch1)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'publication lease acquired')
    call immutable_store_publication_commit(store, publication, 'result', kinds, &
        ids, ierr, epoch2)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'publication commits atomically')
    call test_assert(suite, epoch2 > epoch1, 'publication commit advances epoch')
    call immutable_store_read_lease_acquire(store, 'reader_a', 'reader_start', &
        'materialize', 'blob', object_id, reader, ierr, epoch1)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'read lease acquired')
    call immutable_store_lease_release(store, reader, ierr, epoch2)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, 'read lease releases')

    call test_concurrent_publication_barrier(suite, trim(root), trim(object_id))
    call immutable_store_root_set(store, 'owner_f', 'start_6', 'parallel', &
        kinds, ids, ierr, epoch1)
    call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, &
        'a warm parent cache refreshes after child-process publication')
    call assert_metadata_has(suite, trim(root)//'/.fx-metadata/leases', &
        'R||owner_d|start_4|parallel|blob|'//trim(object_id), &
        'parent refresh preserves child publisher A root')
    call assert_metadata_has(suite, trim(root)//'/.fx-metadata/leases', &
        'R||owner_e|start_5|parallel|blob|'//trim(object_id), &
        'parent refresh preserves child publisher B root')
    call assert_metadata_has(suite, trim(root)//'/.fx-metadata/leases', &
        'R||owner_f|start_6|parallel|blob|'//trim(object_id), &
        'parent refresh adds its own root')
    if (suite%n_fail > 0) then
        call test_suite_summary(suite)
        call test_suite_exit(suite)
        stop
    end if
    call test_large_publication_capacity(suite, trim(root))
    if (suite%n_fail > 0) then
        call test_suite_summary(suite)
        call test_suite_exit(suite)
        stop
    end if
    call test_snapshot_cache_replacement(suite, trim(root), kinds, ids)
    if (suite%n_fail > 0) then
        call test_suite_summary(suite)
        call test_suite_exit(suite)
        stop
    end if

    call get_command_argument(0, executable)
    marker = trim(root)//'/crash-ready'
    child_args = [character(len=512) :: trim(executable), '--crash-worker', &
        trim(root), trim(object_id), trim(marker)]
    call test_process_spawn(child_args, child_pid, ierr)
    call test_assert_equal_int(suite, 0, ierr, &
        'crash worker starts as a separate process')
    call wait_for_file(trim(marker), exists, child_pid, status, child_exited)
    if (child_exited) then
        write (*, '(A,I0,2A)') 'crash worker exited=', status, &
            ' store root=', trim(root)
        call test_assert(suite, .false., &
            'crash worker exited before durable root marker')
        call test_suite_summary(suite)
        call test_suite_exit(suite)
        stop
    end if
    call test_assert(suite, exists, 'crash worker durably commits its root')
    call test_process_signal(child_pid, 9, ierr)
    call test_assert(suite, ierr == 0, 'committed-root worker is killed')
    call wait_for_child(child_pid, 5000, status, completed)
    call test_assert(suite, completed, 'killed worker is reaped')
    call read_metadata_epoch(trim(root)//'/.fx-metadata/leases', epoch3, ierr)
    call test_assert_equal_int(suite, 0, ierr, &
        'restarted reader opens committed root metadata')
    call test_assert(suite, epoch3 >= epoch2, 'recovered epoch is monotonic')
    call assert_metadata_has(suite, trim(root)//'/.fx-metadata/leases', &
        'R||crash_owner|crash_start|recovered|blob|'//trim(object_id), &
        'crash recovery preserves committed root')

    inquire(file=immutable_store_blob_path(store, object_id), exist=exists)
    call test_assert(suite, exists, 'lease updates and releases delete no blob')
    ! Keep the stores as evidence when anything failed; remove them otherwise.
    if (suite%n_fail == 0) then
        ierr = fx_test_remove_tree(trim(root))
        do thread_id = 1, 8
            write(cold_root, '(A,A,I0,A,I0)') trim(scratch_root), &
                '/fx_leases_cold_', proc_pid(), '_', thread_id
            ierr = fx_test_remove_tree(trim(cold_root))
        end do
    end if
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine test_nonstore_root()
        type(immutable_store_t) :: misplaced
        character(len=:), allocatable :: project
        character(len=64) :: empty_ids(1)
        integer :: rc, scanned, deleted
        integer(int64) :: allocated_bytes, reclaimed_bytes
        logical :: metadata_exists

        project = trim(root)//'/ordinary-project'
        rc = fx_test_mkdir_p(project)
        call test_assert_equal_int(suite, 0, rc, 'ordinary project fixture opens')
        ! A stale/misdirected handle must not authorize writes to another root.
        misplaced = store
        misplaced%root_dir = project
        empty_ids(1) = repeat('a', 64)
        call immutable_store_root_set(misplaced, 'wrong_root', 'start', 'result', &
            kinds, empty_ids, rc)
        call test_assert(suite, rc /= IMMUTABLE_OK, 'non-store lease is rejected')
        inquire(file=project//'/.fx-metadata', exist=metadata_exists)
        call test_assert(suite, .not. metadata_exists, &
            'rejected lease writes no project metadata')
        call immutable_store_collect(misplaced, 8, 1, 0_int64, 0_int64, 0, &
            scanned, allocated_bytes, deleted, reclaimed_bytes, rc)
        call test_assert_equal_int(suite, IMMUTABLE_INVALID, rc, &
            'non-store collection is rejected')
        call test_assert_equal_int(suite, 0, deleted, 'non-store deletes nothing')
        inquire(file=project//'/.fx-metadata', exist=metadata_exists)
        call test_assert(suite, .not. metadata_exists, &
            'rejected collection writes no project metadata')
        rc = fx_test_mkdir_p(project//'/blobs/sha256')
        call test_assert_equal_int(suite, 0, rc, 'partial store fixture opens')
        call immutable_store_root_set(misplaced, 'wrong_root', 'start', 'result', &
            kinds, empty_ids, rc)
        call test_assert(suite, rc /= IMMUTABLE_OK, 'partial store is rejected')
        inquire(file=project//'/.fx-metadata', exist=metadata_exists)
        call test_assert(suite, .not. metadata_exists, &
            'partial store rejection writes no metadata')
    end subroutine test_nonstore_root

    subroutine test_snapshot_cache_replacement(s, base, root_kinds, root_ids)
        type(test_suite_t), intent(inout) :: s
        character(len=*), intent(in) :: base
        character(len=*), intent(in) :: root_kinds(:), root_ids(:)
        type(immutable_store_t) :: cache_store
        type(immutable_lease_t) :: graph_lease
        character(len=512) :: cache_root, metadata_path, saved_path, bad_path
        integer :: local_err, unit

        cache_root = trim(base)//'/cache-replacement'
        metadata_path = trim(cache_root)//'/.fx-metadata/leases'
        saved_path = trim(metadata_path)//'.saved'
        bad_path = trim(metadata_path)//'.bad'
        call immutable_store_init(cache_store, trim(cache_root), local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'snapshot cache fixture initializes')
        if (local_err /= IMMUTABLE_OK) return
        call immutable_store_root_set(cache_store, 'cache_owner', 'cache_start', &
            'cache_reason', root_kinds, root_ids, local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'snapshot cache fixture warms a validated snapshot')
        if (local_err /= IMMUTABLE_OK) return

        local_err = fx_test_rename(trim(metadata_path), trim(saved_path))
        call test_assert_equal_int(s, 0, local_err, &
            'snapshot collection removes the cached path')
        if (local_err /= 0) return
        call immutable_store_graph_read_lease_acquire(cache_store, 'cache_owner', &
            'cache_start', 'collected', graph_lease, local_err)
        call test_assert_equal_int(s, IMMUTABLE_MISSING, local_err, &
            'collection invalidates the process-local snapshot cache')
        local_err = fx_test_rename(trim(saved_path), trim(metadata_path))
        call test_assert_equal_int(s, 0, local_err, &
            'collected snapshot is restored for replacement check')
        if (local_err /= 0) return
        call immutable_store_root_set(cache_store, 'cache_owner', 'cache_start', &
            'cache_reason', root_kinds, root_ids, local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'restored snapshot is parsed and cached again')
        if (local_err /= IMMUTABLE_OK) return

        open(newunit=unit, file=trim(bad_path), status='replace', &
            action='write', iostat=local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'corrupt replacement fixture opens')
        if (local_err /= 0) return
        write(unit, '(A)', iostat=local_err) 'fxleases2|12'
        if (local_err == 0) write(unit, '(A)', iostat=local_err) &
            'G|R||cache_owner|cache_start|cache_reason|blob'
        if (local_err == 0) write(unit, '(A)', iostat=local_err) 'O|not-an-id'
        close(unit)
        call test_assert_equal_int(s, 0, local_err, &
            'corrupt replacement fixture is written')
        if (local_err /= 0) return
        local_err = fx_test_rename(trim(bad_path), trim(metadata_path))
        call test_assert_equal_int(s, 0, local_err, &
            'corrupt snapshot replaces the cached inode atomically')
        if (local_err /= 0) return
        call immutable_store_graph_read_lease_acquire(cache_store, 'cache_owner', &
            'cache_start', 'corrupt replacement', graph_lease, local_err)
        call test_assert_equal_int(s, IMMUTABLE_IO_ERROR, local_err, &
            'corrupt replacement is rejected instead of served from cache')
    end subroutine test_snapshot_cache_replacement

    subroutine test_large_publication_capacity(s, base)
        type(test_suite_t), intent(inout) :: s
        character(len=*), intent(in) :: base
        type(immutable_store_t) :: capacity_store
        type(immutable_lease_t) :: capacity_lease, graph_lease
        character(len=512) :: capacity_root, metadata_path, payload_path, blob_path
        character(len=512) :: uncovered_payload_path
        character(len=1100) :: row
        character(len=64) :: identity, expected_id, actual_id, uncovered_id
        character(len=64) :: bootstrap_ids(1)
        character(len=238) :: owner_field, start_field, reason_field, kind_field
        character(len=4) :: group_suffix
        character(len=8) :: bootstrap_kinds(1) = ['blob    ']
        character(len=8), allocatable :: kinds(:)
        character(len=64), allocatable :: ids(:)
        character(len=1) :: payload(8) = &
            ['n', 'e', 'w', 'b', 'l', 'o', 'b', char(10)]
        character(len=1) :: uncovered_payload(8) = &
            ['u', 'n', 'c', 'o', 'v', 'e', 'r', char(10)]
        integer(int64), parameter :: snapshot_limit = &
            16_int64 * 1024_int64 * 1024_int64
        integer(int64) :: acquired_epoch, after_put_epoch, released_epoch
        integer(int64) :: before_uncovered_epoch
        integer(int64) :: graph_epoch, graph_released_epoch, roots_released_epoch
        integer(int64) :: fixture_size, publication_bytes
        integer :: local_err, unit, i, g
        logical :: blob_exists

        capacity_root = trim(base)//'/capacity'
        metadata_path = trim(capacity_root)//'/.fx-metadata/leases'
        call immutable_store_init(capacity_store, trim(capacity_root), local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'large lease fixture store initializes')
        if (local_err /= IMMUTABLE_OK) return

        bootstrap_ids(1) = repeat('0', 64)
        call immutable_store_root_set(capacity_store, 'fixture', 'start', &
            'bootstrap', bootstrap_kinds, bootstrap_ids, local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'large lease fixture metadata initializes')
        if (local_err /= IMMUTABLE_OK) return

        open(newunit=unit, file=trim(metadata_path), status='replace', &
            action='write', iostat=local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'large lease snapshot opens')
        if (local_err /= 0) return
        write(unit, '(a)', iostat=local_err) 'fxleases1|0'
        start_field = repeat('s', len(start_field))
        reason_field = repeat('r', len(reason_field))
        kind_field = repeat('k', len(kind_field))
        do g = 1, 16
            write(group_suffix, '(I4.4)') g
            owner_field = repeat('o', 231)//'grp'//group_suffix
            do i = 1, 1017
                if (local_err /= 0) exit
                identity = lease_test_id((g - 1) * 1017 + i)
                row = 'R||'//owner_field//'|'//start_field//'|'//reason_field// &
                    '|'//kind_field//'|'//identity
                if (g == 1 .and. i == 1) call test_assert(s, &
                    len_trim(row) == 1023, &
                    'legacy lease rows fit the previous 1024-byte reader limit')
                write(unit, '(a)', iostat=local_err) trim(row)
            end do
            if (local_err /= 0) exit
        end do
        do i = 1, 8
            if (local_err /= 0) exit
            identity = lease_test_id(200000 + i)
            row = 'R||sentinel-owner|sentinel-start|sentinel-reason|blob|'//identity
            write(unit, '(a)', iostat=local_err) trim(row)
        end do
        close(unit)
        call test_assert_equal_int(s, 0, local_err, &
            'large lease snapshot fixture is written')
        if (local_err /= 0) return
        identity = lease_test_id(300001)
        row = 'P|P1|fo-generation-capture|capture-start|'// &
            'generation-capture|blob|'//identity
        publication_bytes = 1000_int64 * int(len_trim(row) + 1, int64)
        inquire(file=trim(metadata_path), size=fixture_size, iostat=local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'large lease snapshot size is available')
        if (local_err /= 0) return
        call test_assert(s, fixture_size < snapshot_limit, &
            'legacy-valid lease fixture starts below the snapshot byte limit')
        call test_assert(s, fixture_size + publication_bytes > snapshot_limit, &
            'the publication exceeds the old snapshot byte limit')

        allocate(kinds(1000), ids(1000))
        kinds = 'blob'
        do i = 1, size(ids)
            ids(i) = lease_test_id(100000 + i)
        end do
        payload_path = trim(capacity_root)//'/generation-payload'
        call write_bytes(trim(payload_path), payload, local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'bulk-publication payload fixture is written')
        if (local_err /= 0) return
        call immutable_store_hash_file(trim(payload_path), expected_id, local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'bulk-publication payload identity is computed')
        if (local_err /= IMMUTABLE_OK) return
        ids(1) = expected_id
        call immutable_store_publication_lease_acquire(capacity_store, &
            'fo-generation-capture', 'capture-start', 'generation-capture', &
            kinds, ids, capacity_lease, local_err, acquired_epoch)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'large publication fits a bounded lease snapshot near the old row cap')
        if (local_err /= IMMUTABLE_OK) return

        call immutable_store_put_blob(capacity_store, trim(payload_path), &
            actual_id, local_err, capacity_lease)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'a bulk publication lease protects a missing blob while it is written')
        call test_assert(s, actual_id == expected_id, &
            'the protected blob keeps its content-addressed identity')
        if (local_err == IMMUTABLE_OK) then
            blob_path = immutable_store_blob_path(capacity_store, actual_id)
            call test_assert(s, file_matches_bytes(trim(blob_path), payload), &
                'the protected publication contains the exact source bytes')
        end if
        call read_metadata_epoch(trim(metadata_path), after_put_epoch, local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'metadata epoch can be read after protected blob publication')
        call test_assert(s, after_put_epoch == acquired_epoch, &
            'publishing under the bulk lease performs no nested lease writes')

        do g = 1, 16
            write(group_suffix, '(I4.4)') g
            owner_field = repeat('o', 231)//'grp'//group_suffix
            call immutable_store_graph_read_lease_acquire(capacity_store, &
                trim(owner_field), trim(start_field), 'roundtrip', graph_lease, &
                local_err, graph_epoch)
            call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
                'compacted generation roots can be read as a graph')
            if (local_err /= IMMUTABLE_OK) return
            call immutable_store_lease_release(capacity_store, graph_lease, &
                local_err, graph_released_epoch)
            call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
                'graph lease from compacted roots releases')
            call test_assert(s, graph_released_epoch == graph_epoch + 1_int64, &
                'graph lease release advances the compacted snapshot once')
            call immutable_store_reason_release(capacity_store, trim(owner_field), &
                trim(start_field), trim(reason_field), local_err, &
                roots_released_epoch)
            call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
                'compacted generation roots can be released by their identity')
            call test_assert(s, &
                roots_released_epoch == graph_released_epoch + 1_int64, &
                'root release advances the compacted snapshot once')
            call immutable_store_graph_read_lease_acquire(capacity_store, &
                trim(owner_field), trim(start_field), 'after-release', graph_lease, &
                local_err)
            call test_assert_equal_int(s, IMMUTABLE_MISSING, local_err, &
                'released generation roots no longer produce a graph lease')
            if (local_err /= IMMUTABLE_MISSING) return
        end do

        call immutable_store_graph_read_lease_acquire(capacity_store, &
            'sentinel-owner', 'sentinel-start', 'sentinel-read', graph_lease, &
            local_err, graph_epoch)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'unrelated sentinel roots survive compacted generation updates')
        if (local_err /= IMMUTABLE_OK) return
        call immutable_store_lease_release(capacity_store, graph_lease, local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'sentinel graph lease releases after compacted updates')
        call read_metadata_epoch(trim(metadata_path), after_put_epoch, local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'metadata epoch can be read after compacted round-trip checks')

        uncovered_payload_path = trim(capacity_root)//'/uncovered-payload'
        call write_bytes(trim(uncovered_payload_path), uncovered_payload, local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'uncovered publication payload fixture is written')
        if (local_err /= 0) return
        call immutable_store_hash_file(trim(uncovered_payload_path), uncovered_id, &
            local_err)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'uncovered publication identity is computed')
        if (local_err /= IMMUTABLE_OK) return
        call immutable_store_put_blob(capacity_store, &
            trim(uncovered_payload_path), actual_id, local_err, capacity_lease)
        call test_assert_equal_int(s, IMMUTABLE_INVALID, local_err, &
            'a bulk lease cannot publish a blob outside its protection scope')
        call test_assert(s, actual_id == uncovered_id, &
            'the rejected blob still reports its content identity')
        blob_path = immutable_store_blob_path(capacity_store, uncovered_id)
        inquire(file=trim(blob_path), exist=blob_exists)
        call test_assert(s, .not. blob_exists, &
            'an uncovered blob is not materialized')
        call read_metadata_epoch(trim(metadata_path), before_uncovered_epoch, &
            local_err)
        call test_assert_equal_int(s, 0, local_err, &
            'metadata epoch can be read after rejected publication')
        call test_assert(s, before_uncovered_epoch == after_put_epoch, &
            'an uncovered publication does not mutate lease metadata')

        call immutable_store_lease_release(capacity_store, capacity_lease, &
            local_err, released_epoch)
        call test_assert_equal_int(s, IMMUTABLE_OK, local_err, &
            'large publication lease releases after the expanded snapshot')
        call test_assert(s, released_epoch == after_put_epoch + 1_int64, &
            'bulk lease release is the only metadata update after the round trips')
    end subroutine test_large_publication_capacity

    function lease_test_id(value) result(identity)
        integer, intent(in) :: value
        character(len=64) :: identity
        character(len=16), parameter :: digits = '0123456789abcdef'
        integer :: remaining, nibble, position

        identity = repeat('0', 64)
        remaining = value
        do position = 64, 57, -1
            nibble = mod(remaining, 16)
            identity(position:position) = digits(nibble + 1:nibble + 1)
            remaining = remaining / 16
        end do
    end function lease_test_id

    subroutine crash_worker()
        type(immutable_store_t) :: child_store
        character(len=512) :: child_root, ready
        character(len=64) :: child_id
        character(len=64) :: child_ids(1)
        character(len=8) :: child_kinds(1) = ['blob    ']
        integer :: local_err, unit

        call get_command_argument(2, child_root)
        call get_command_argument(3, child_id)
        call get_command_argument(4, ready)
        call immutable_store_init(child_store, trim(child_root), local_err)
        if (local_err /= IMMUTABLE_OK) then
            write (*, '(A,I0,2A)') 'crash worker store init error=', &
                local_err, ' root=', trim(child_root)
            stop 41
        end if
        child_ids(1) = child_id
        call immutable_store_root_set(child_store, 'crash_owner', 'crash_start', &
            'recovered', child_kinds, child_ids, local_err)
        if (local_err /= IMMUTABLE_OK) stop 41
        open(newunit=unit, file=trim(ready), status='replace', action='write')
        write(unit, '(A)') 'ready'
        close(unit)
        do
        end do
    end subroutine crash_worker

    subroutine barrier_worker()
        type(immutable_store_t) :: child_store
        type(immutable_lease_t) :: child_lease
        character(len=512) :: child_root, owner, owner_start
        character(len=512) :: ready, release, done
        character(len=64) :: child_id, child_ids(1)
        character(len=8) :: child_kinds(1) = ['blob    ']
        integer :: local_err, unit

        call get_command_argument(2, child_root)
        call get_command_argument(3, owner)
        call get_command_argument(4, owner_start)
        call get_command_argument(5, child_id)
        call get_command_argument(6, ready)
        call get_command_argument(7, release)
        call get_command_argument(8, done)
        call immutable_store_init(child_store, trim(child_root), local_err)
        if (local_err /= IMMUTABLE_OK) write (*, '(A,I0,2A)') &
            'barrier store init error=', local_err, ' root=', trim(child_root)
        child_ids(1) = child_id
        call immutable_store_publication_lease_acquire(child_store, trim(owner), &
            trim(owner_start), 'parallel', child_kinds, child_ids, child_lease, &
            local_err)
        if (local_err /= IMMUTABLE_OK) then
            write (*, '(A,I0,2A)') 'publication lease error=', local_err, &
                ' root=', trim(child_root)
            stop 42
        end if
        open(newunit=unit, file=trim(ready), status='replace', action='write')
        write(unit, '(A)') 'ready'
        close(unit)
        call wait_for_file(trim(release), exists)
        if (.not. exists) stop 43
        call immutable_store_publication_commit(child_store, child_lease, &
            'parallel', child_kinds, child_ids, local_err)
        if (local_err /= IMMUTABLE_OK) stop 44
        open(newunit=unit, file=trim(done), status='replace', action='write')
        write(unit, '(A)') 'committed'
        close(unit)
    end subroutine barrier_worker

    subroutine test_concurrent_publication_barrier(s, base, id)
        type(test_suite_t), intent(inout) :: s
        character(len=*), intent(in) :: base, id
        character(len=512) :: child, ready_a, ready_b, done_a, done_b
        character(len=512) :: release, arguments(9)
        integer :: launch_error, pid_a, pid_b, exit_a, exit_b, signal_error
        logical :: ready, complete_a, complete_b, exited

        call get_command_argument(0, child)
        ready_a = trim(base)//'/parallel-a-ready'
        ready_b = trim(base)//'/parallel-b-ready'
        done_a = trim(base)//'/parallel-a-done'
        done_b = trim(base)//'/parallel-b-done'
        release = trim(base)//'/parallel-release'
        arguments = [character(len=512) :: trim(child), '--barrier-worker', &
            trim(base), 'owner_d', 'start_4', trim(id), trim(ready_a), &
            trim(release), trim(done_a)]
        call test_process_spawn(arguments, pid_a, launch_error)
        call test_assert_equal_int(s, 0, launch_error, 'publisher A launches')
        arguments(4) = 'owner_e'
        arguments(5) = 'start_5'
        arguments(7) = trim(ready_b)
        arguments(9) = trim(done_b)
        call test_process_spawn(arguments, pid_b, launch_error)
        call test_assert_equal_int(s, 0, launch_error, 'publisher B launches')
        call wait_for_file(trim(ready_a), ready, pid_a, exit_a, exited)
        if (exited) then
            call test_assert(s, .false., &
                'publisher A exited before its readiness marker')
            call test_process_signal(pid_b, 9, signal_error)
            call wait_for_child(pid_b, 1000, exit_b, complete_b)
            return
        end if
        call test_assert(s, ready, 'publisher A holds its lease at barrier')
        call wait_for_file(trim(ready_b), ready, pid_b, exit_b, exited)
        if (exited) then
            call test_assert(s, .false., &
                'publisher B exited before its readiness marker')
            call test_process_signal(pid_a, 9, signal_error)
            call wait_for_child(pid_a, 1000, exit_a, complete_a)
            return
        end if
        call test_assert(s, ready, 'publisher B holds its lease at barrier')
        call create_marker(trim(release))
        call test_assert_equal_int(s, 0, launch_error, 'barrier workers launch')
        call wait_for_file(trim(done_a), ready)
        call test_assert(s, ready, 'publisher A commits after the barrier')
        call wait_for_file(trim(done_b), ready)
        call test_assert(s, ready, 'publisher B commits after the barrier')
        call wait_for_child(pid_a, 15000, exit_a, complete_a)
        call wait_for_child(pid_b, 15000, exit_b, complete_b)
        call test_assert(s, complete_a, 'publisher A process is reaped')
        call test_assert(s, complete_b, 'publisher B process is reaped')
        call test_assert_equal_int(s, 0, exit_a, 'publisher A exits successfully')
        call test_assert_equal_int(s, 0, exit_b, 'publisher B exits successfully')
        call assert_metadata_has(s, trim(base)//'/.fx-metadata/leases', &
            'R||owner_d|start_4|parallel|blob|'//id, &
            'concurrent publisher A root is retained')
        call assert_metadata_has(s, trim(base)//'/.fx-metadata/leases', &
            'R||owner_e|start_5|parallel|blob|'//id, &
            'concurrent publisher B root is retained')
    end subroutine test_concurrent_publication_barrier

    subroutine write_bytes(path, content, local_err)
        character(len=*), intent(in) :: path
        character(len=1), intent(in) :: content(:)
        integer, intent(out) :: local_err
        integer :: unit, i

        open(newunit=unit, file=path, status='replace', access='stream', &
            form='unformatted', iostat=local_err)
        if (local_err /= 0) return
        do i = 1, size(content)
            write(unit, iostat=local_err) content(i)
            if (local_err /= 0) exit
        end do
        close(unit)
    end subroutine write_bytes

    logical function file_matches_bytes(path, expected)
        character(len=*), intent(in) :: path
        character(len=1), intent(in) :: expected(:)
        character(len=1) :: actual
        integer :: file_size, i, ios, unit

        file_matches_bytes = .false.
        inquire(file=trim(path), size=file_size, iostat=ios)
        if (ios /= 0) return
        if (file_size /= size(expected)) return
        open(newunit=unit, file=trim(path), status='old', access='stream', &
            form='unformatted', action='read', iostat=ios)
        if (ios /= 0) return
        file_matches_bytes = .true.
        do i = 1, size(expected)
            read(unit, iostat=ios) actual
            if (ios /= 0) then
                file_matches_bytes = .false.
                exit
            end if
            if (actual == expected(i)) cycle
            file_matches_bytes = .false.
            exit
        end do
        close(unit)
    end function file_matches_bytes

    subroutine create_marker(path)
        character(len=*), intent(in) :: path
        integer :: unit

        open(newunit=unit, file=path, status='replace', action='write')
        write(unit, '(A)') 'release'
        close(unit)
    end subroutine create_marker

    subroutine wait_for_file(path, found, child_pid, child_status, child_exited)
        character(len=*), intent(in) :: path
        logical, intent(out) :: found
        integer, intent(in), optional :: child_pid
        integer, intent(out), optional :: child_status
        logical, intent(out), optional :: child_exited
        integer :: i, state, status

        found = .false.
        if (present(child_exited)) child_exited = .false.
        do i = 1, 500
            inquire(file=path, exist=found)
            if (found) return
            if (present(child_pid)) then
                call test_process_wait_once(child_pid, status, state)
                if (state /= 0) then
                    if (present(child_status)) child_status = status
                    if (present(child_exited)) child_exited = .true.
                    return
                end if
            end if
            call test_process_sleep_ms(10)
        end do
    end subroutine wait_for_file

    subroutine wait_for_child(pid, timeout_ms, exit_status, completed)
        integer, intent(in) :: pid, timeout_ms
        integer, intent(out) :: exit_status
        logical, intent(out) :: completed
        integer :: child_state, signal_error
        integer(int64) :: deadline

        completed = .false.
        exit_status = -1
        deadline = test_process_clock_ms() + int(timeout_ms, int64)
        do
            call test_process_wait_once(pid, exit_status, child_state)
            if (child_state == 1) then
                completed = .true.
                return
            end if
            if (child_state < 0) exit
            if (test_process_clock_ms() >= deadline) exit
    call test_process_sleep_ms(5)
    end do
        call test_process_signal(pid, 9, signal_error)
        deadline = test_process_clock_ms() + 5000_int64
        do
            call test_process_wait_once(pid, exit_status, child_state)
            if (child_state == 1) then
                completed = .true.
                return
            end if
            if (child_state < 0) exit
            if (test_process_clock_ms() >= deadline) exit
            call test_process_sleep_ms(5)
        end do
    end subroutine wait_for_child

    subroutine test_legacy_rows_dropped()
        !! Rows of the retired lease-based action store pin nothing; the next
        !! snapshot rewrite drops them and keeps every current row.
        character(len=:), allocatable :: snapshot, legacy_id
        integer :: unit, local_err, k

        snapshot = trim(root)//'/.fx-metadata/leases'
        legacy_id = repeat('ab', 32)
        open(newunit=unit, file=snapshot, status='old', position='append', &
            action='write', iostat=local_err)
        call test_assert_equal_int(suite, 0, local_err, &
            'legacy lease fixture opens')
        if (local_err /= 0) return
        write(unit, '(A)') 'R||legacy_key|fx-action-v1|bound|tree|'//legacy_id
        write(unit, '(A)') 'L|L1|fx-publisher|legacy_start|publish|blob|'// &
            legacy_id
        ! A compact group needs at least eight members.
        write(unit, '(A)') 'G|R||fx-action-files|legacy_start|bound|blob'
        do k = 1, 8
            write(unit, '(A,I2.2,A)') 'O|', k, repeat('cd', 31)
        end do
        close(unit)
        call immutable_store_root_set(store, 'owner_b', 'start_2', 'result', &
            kinds, ids, ierr, epoch2)
        call test_assert_equal_int(suite, IMMUTABLE_OK, ierr, &
            'unchanged roots over legacy rows succeed')
        call test_assert(suite, .not. metadata_contains(snapshot, 'fx-action-v1'), &
            'legacy action rows are dropped on rewrite')
        call test_assert(suite, .not. metadata_contains(snapshot, 'fx-publisher'), &
            'legacy publisher rows are dropped on rewrite')
        call test_assert(suite, &
            .not. metadata_contains(snapshot, 'fx-action-files'), &
            'legacy compact groups are dropped on rewrite')
        call test_assert(suite, .not. metadata_contains(snapshot, repeat('cd', 31)), &
            'legacy compact group objects are dropped on rewrite')
        call assert_metadata_has(suite, snapshot, &
            'R||owner_b|start_2|result|blob|'//trim(object_id), &
            'current roots survive the legacy row cleanup')
        call immutable_store_root_set(store, 'owner_b', 'start_2', 'result', &
            kinds, ids, ierr, epoch3)
        call test_assert(suite, epoch3 == epoch2, &
            'a clean snapshot is not rewritten for equal roots')
    end subroutine test_legacy_rows_dropped

    logical function metadata_contains(path, needle) result(found)
        character(len=*), intent(in) :: path, needle
        character(len=2048) :: line
        integer :: unit, local_err

        found = .false.
        open(newunit=unit, file=path, status='old', action='read', &
            iostat=local_err)
        if (local_err /= 0) return
        do
            read(unit, '(A)', iostat=local_err) line
            if (local_err /= 0) exit
            if (index(line, needle) > 0) found = .true.
        end do
        close(unit)
    end function metadata_contains

    subroutine assert_metadata_has(s, path, needle, label)
        type(test_suite_t), intent(inout) :: s
        character(len=*), intent(in) :: path, needle, label
        character(len=2048) :: line
        integer :: unit, local_err
        logical :: found

        found = .false.
        open(newunit=unit, file=path, status='old', action='read', &
            iostat=local_err)
        if (local_err == 0) then
            do
                read(unit, '(A)', iostat=local_err) line
                if (local_err /= 0) exit
                if (index(line, needle) > 0) found = .true.
            end do
            close(unit)
        end if
        call test_assert(s, found, label)
    end subroutine assert_metadata_has

    subroutine read_metadata_epoch(path, value, local_err)
        character(len=*), intent(in) :: path
        integer(kind=8), intent(out) :: value
        integer, intent(out) :: local_err
        character(len=128) :: line
        integer :: unit, sep

        value = -1
        open(newunit=unit, file=path, status='old', action='read', &
            iostat=local_err)
        if (local_err /= 0) return
        read(unit, '(A)', iostat=local_err) line
        close(unit)
        if (local_err /= 0) return
        sep = index(line, '|')
        if (sep <= 0) then
            local_err = 1
            return
        end if
        read(line(sep + 1:), *, iostat=local_err) value
    end subroutine read_metadata_epoch

end program test_immutable_leases
