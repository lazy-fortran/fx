program test_action_cache
    use fx_action_cache, only: cache_t, HASH_LEN, action_cache_root, &
        cache_store_action, cache_restore_action, cache_lookup, &
        cache_action_mod_key, cache_store_binary, cache_binary_matches, &
        cache_restore_binary, &
        cache_source_tree_hash, cache_set_file_hash_hook, &
        cache_clear_file_hash_hook
    use fx_cache, only: cache_init
    use fx_cache_key, only: cache_file_content_key, cache_digest, cache_key_for
    use fx_proc, only: proc_exec, proc_result_t
    use fx_action_result_store, only: action_result_store_t, &
        action_result_store_init, action_result_preview, action_result_file_mode, &
        action_result_manifest_preview, ACTION_RESULT_OK, ACTION_RESULT_CORRUPT
    use fx_immutable_manifest, only: immutable_tree_entry_t
    use fx_tiered_store, only: tiered_read_store, tiered_key, tiered_flush
    use fx_immutable_store, only: immutable_store_blob_path
    use fx_test_fs, only: fx_test_mkdir_p, fx_test_remove_tree, fx_test_chmod
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_int, test_assert_equal_str, test_suite_summary, &
        test_suite_exit
    implicit none

    type(test_suite_t) :: suite
    integer :: hook_calls = 0

    call test_suite_init(suite, 'fx_action_cache')
    ! Tiering stays on, but in a private RAM tier: these cases corrupt
    ! payloads, which must never touch the user's shared tier.
    call private_ram_tier(temp_root('ram-tier'))


    call test_root_resolution(suite)
    call test_action_round_trip(suite)
    call test_concurrent_round_trip(suite)
    call test_smod_round_trip(suite)
    call test_multiple_interfaces(suite)
    call test_action_result_warm_validation(suite)
    call test_smod_requirement(suite)
    call test_smod_metadata_rejection(suite)
    call test_binary_fingerprint(suite)
    call test_refused_ram_tier(suite)
    call test_v2_only(suite)
    call test_file_hash_hook(suite)
    call test_include_search_dirs(suite)
    call test_key_completeness(suite)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine private_ram_tier(dir)
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
        character(len=*), intent(in) :: dir
        interface
            integer(c_int) function setenv(n, v, o) bind(C, name='setenv')
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: n(*), v(*)
                integer(c_int), value :: o
            end function setenv
        end interface
        if (setenv('FX_CACHE_RAM_DIR'//c_null_char, dir//c_null_char, 1_c_int) /= 0) &
            stop 2
    end subroutine private_ram_tier

    subroutine test_concurrent_round_trip(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: root
        character(len=1024) :: paths(4)
        character(len=32) :: names(4), payloads(4)
        integer :: lane, failures(4)

        root = temp_root('concurrent')
        call cleanup_tree(root)
        do lane = 1, 4
            paths(lane) = root//'/'//repeat('x', lane*7)
            names(lane) = 'unit_'//repeat('m', lane*5)
            payloads(lane) = repeat('v', lane*9)
            call make_dir(trim(paths(lane))//'/source')
            call make_dir(trim(paths(lane))//'/restored')
            call write_file(trim(paths(lane))//'/source/object.o', &
                trim(payloads(lane)))
            call write_file(trim(paths(lane))//'/source/'//trim(names(lane))// &
                '.mod', 'module '//trim(payloads(lane)))
        end do
        !$omp parallel do num_threads(4)
        do lane = 1, 4
            call concurrent_round_trip(trim(paths(lane)), trim(names(lane)), &
                trim(payloads(lane)), failures(lane))
        end do
        !$omp end parallel do
        call test_assert_equal_int(suite, 0, sum(failures), &
            'concurrent varied-length caches restore exact object and module bytes')
        call cleanup_tree(root)
    end subroutine test_concurrent_round_trip

    subroutine concurrent_round_trip(root, name, payload, failures)
        character(len=*), intent(in) :: root, name, payload
        integer, intent(out) :: failures
        type(cache_t) :: cache
        character(len=HASH_LEN) :: output_id
        integer :: ierr, iteration
        logical :: restored

        failures = 0
        do iteration = 1, 8
            call cache_init(cache, root//'/cache')
            call cache_store_action(cache, 'action', root//'/source/object.o', &
                root//'/source', [name], output_id, ierr)
            if (ierr /= 0) failures = failures + 1
            call delete_file(root//'/restored/object.o')
            call delete_file(root//'/restored/'//name//'.mod')
            call cache_restore_action(cache, 'action', root//'/restored/object.o', &
                root//'/restored', restored)
            if (.not. restored) failures = failures + 1
            if (.not. file_has_bytes(root//'/restored/object.o', payload)) &
                failures = failures + 1
            if (.not. file_has_bytes(root//'/restored/'//name//'.mod', &
                'module '//payload)) failures = failures + 1
            call cache_restore_action(cache, 'action', root//'/restored/object.o', &
                root//'/restored', restored)
            if (.not. restored) failures = failures + 1
        end do
    end subroutine concurrent_round_trip

    subroutine test_root_resolution(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=512) :: root

        call action_cache_root('FX_ABSENT_ENV_9db3', 'mytool', root)
        call test_assert(suite, &
            index(trim(root), '/.cache/mytool') > 0, &
            'action_cache_root falls back to HOME/.cache/<subdir>')
    end subroutine test_root_resolution

    subroutine test_action_round_trip(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: store_c, restore_c
        character(len=:), allocatable :: root, src_dir, dst_dir
        character(len=:), allocatable :: obj_path, mod_path, obj2, mod2
        character(len=HASH_LEN) :: out_id, out_id2, mkey, mkey_after
        integer :: ierr, content_size
        logical :: restored, hit, found

        root = temp_root('action')
        src_dir = root//'/src'
        dst_dir = root//'/dst'
        call cleanup_tree(root)
        call make_dir(src_dir)
        call make_dir(dst_dir)

        obj_path = src_dir//'/widget.o'
        mod_path = src_dir//'/widget.mod'
        call write_file(obj_path, 'OBJECT-PAYLOAD-12345')
        call write_file(mod_path, 'MODULE-PAYLOAD-67890')

        call cache_init(store_c, root//'/cache')
        call cache_store_action(store_c, 'act-widget', obj_path, src_dir, &
            ['Widget'], out_id, ierr)
        call test_assert(suite, ierr == 0, 'action store succeeds')
        call test_assert(suite, len_trim(out_id) == HASH_LEN, &
            'store returns full-length output id')
        call cache_file_content_key(mod_path, 'mod', mkey, content_size, ierr)
        call cache_init(restore_c, root//'/cache')
        hit = cache_lookup(restore_c, 'act-widget')
        call test_assert(suite, hit, 'fresh cache reports action hit')

        call cache_action_mod_key(restore_c, 'act-widget', mkey, found)
        call test_assert(suite, found .and. len_trim(mkey) == HASH_LEN, &
            'mod key recovered from v2 result')
        call cache_action_mod_key(restore_c, 'act-widget', mkey_after, found)
        call test_assert(suite, found .and. mkey_after == mkey, &
            'module dependency key comes from the immutable result')

        obj2 = dst_dir//'/widget.o'
        mod2 = dst_dir//'/widget.mod'
        call cache_restore_action(restore_c, 'act-widget', obj2, dst_dir, &
            restored, out_id2)
        call test_assert(suite, restored, 'restore into fresh dir succeeds')
        call test_assert_equal_str(suite, trim(out_id), trim(out_id2), &
            'restored output id matches stored id')
        call test_assert(suite, files_equal(obj_path, obj2), &
            'restored object payload matches original')
        call test_assert(suite, files_equal(mod_path, mod2), &
            'restored mod payload matches original')

        call cleanup_tree(root)
    end subroutine test_action_round_trip

    subroutine test_smod_round_trip(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, stem, obj_path, mod_path, smod_path
        character(len=HASH_LEN) :: first_id, second_id, restored_id
        integer :: ierr
        logical :: restored

        root = temp_root('smod')
        call cleanup_tree(root)
        call make_dir(root)
        obj_path = root//'/root.o'
        mod_path = root//'/root.mod'
        ! Exercise a composite ancestor@child name beyond the old 132-byte limit.
        stem = repeat('a', 120)//'@'//repeat('b', 120)
        smod_path = root//'/'//stem//'.smod'
        call write_file(obj_path, 'OBJECT-BYTES')
        call write_file(mod_path, 'MODULE-BYTES')
        call write_file(smod_path, 'SUBMODULE-BYTES-ONE')
        call cache_init(c, root//'/cache')
        call cache_store_action(c, 'smod-first', obj_path, root, ['Root'], &
            first_id, ierr, [stem])
        call test_assert(suite, ierr == 0, 'store object, mod and long-name smod')
        call delete_file(obj_path)
        call delete_file(mod_path)
        call delete_file(smod_path)
        call cache_restore_action(c, 'smod-first', obj_path, root, restored, &
            restored_id, required_smod_names=[stem])
        call test_assert(suite, restored, 'restore all deleted compiler outputs')
        call test_assert_equal_str(suite, trim(first_id), trim(restored_id), &
            'submodule output identity survives v2 restoration')
        call test_assert(suite, file_has_bytes(obj_path, 'OBJECT-BYTES'), &
            'restored object bytes match the independent payload')
        call test_assert(suite, file_has_bytes(mod_path, 'MODULE-BYTES'), &
            'restored module bytes match the independent payload')
        call test_assert(suite, file_has_bytes(smod_path, 'SUBMODULE-BYTES-ONE'), &
            'restored submodule bytes match the independent payload')
        call write_file(smod_path, 'SUBMODULE-BYTES-TWO')
        call cache_store_action(c, 'smod-second', obj_path, root, ['Root'], &
            second_id, ierr, [stem])
        call test_assert(suite, ierr == 0 .and. first_id /= second_id, &
            'submodule content participates in the output identity')
        call cache_restore_action(c, 'smod-first', obj_path, root, restored, &
            required_smod_names=[stem])
        call test_assert(suite, restored, 'repair changed local submodule output')
        call test_assert(suite, file_has_bytes(smod_path, 'SUBMODULE-BYTES-ONE'), &
            'repair restores the recorded submodule content')
        call cleanup_tree(root)
    end subroutine test_smod_round_trip

    subroutine test_multiple_interfaces(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, outputs, object
        character(len=HASH_LEN) :: published, restored_id, first_key, changed_key
        integer :: ierr, i
        logical :: restored, first_found, changed_found
        character(len=6), parameter :: names(2) = ['first ', 'second']

        root = temp_root('multiple-interfaces')
        call cleanup_tree(root)
        call make_dir(root)
        outputs = root//'/outputs'
        call make_dir(outputs)
        object = outputs//'/object.o'
        call write_file(object, 'KNOWN OBJECT')
        do i = 1, size(names)
            call write_file(outputs//'/'//trim(names(i))//'.mod', &
                trim(names(i))//' MODULE BYTES')
            call write_file(outputs//'/'//trim(names(i))//'.smod', &
                trim(names(i))//' SUBMODULE BYTES')
        end do
        call cache_init(c, root//'/cache')
        call cache_store_action(c, 'complete', object, outputs, names, &
            published, ierr, smod_names=names)
        call test_assert(suite, ierr == 0, 'publish two modules and two submodules')
        call cleanup_tree(outputs)
        call make_dir(outputs)
        call cache_restore_action(c, 'complete', object, outputs, restored, &
            restored_id, required_mod_names=names, required_smod_names=names)
        call test_assert(suite, restored, 'restore every required interface')
        call test_assert_equal_str(suite, published, restored_id, &
            'complete restoration retains canonical result identity')
        do i = 1, size(names)
            call test_assert(suite, file_has_bytes(outputs//'/'//trim(names(i))// &
                '.mod', trim(names(i))//' MODULE BYTES'), &
                'module payload survives independent restoration')
            call test_assert(suite, file_has_bytes(outputs//'/'//trim(names(i))// &
                '.smod', trim(names(i))//' SUBMODULE BYTES'), &
                'submodule payload survives independent restoration')
        end do
        call cache_action_mod_key(c, 'complete', first_key, first_found)
        call write_file(outputs//'/second.mod', 'CHANGED SECOND INTERFACE')
        call cache_store_action(c, 'changed-second', object, outputs, names, &
            published, ierr, smod_names=names)
        call cache_action_mod_key(c, 'changed-second', changed_key, changed_found)
        call test_assert(suite, first_found .and. changed_found, &
            'complete interface packets expose dependency identities')
        call test_assert(suite, first_key /= changed_key, &
            'second module interface bytes change dependency identity')
        call cache_store_action(c, 'incomplete', object, outputs, &
            names(:1), published, ierr)
        call test_assert(suite, ierr == 0, &
            'seed historical incomplete interface packet')
        call write_file(object, 'UNTOUCHED DESTINATION')
        call cache_restore_action(c, 'incomplete', object, outputs, restored, &
            required_mod_names=names)
        call test_assert(suite, .not. restored, 'missing second module rejects packet')
        call test_assert(suite, file_has_bytes(object, 'UNTOUCHED DESTINATION'), &
            'rejected packet never overwrites destination object')
        call cache_restore_action(c, 'complete', object, outputs, restored, &
            required_smod_names=['absent'])
        call test_assert(suite, .not. restored, &
            'missing required submodule rejects packet')
        call test_assert(suite, file_has_bytes(object, 'UNTOUCHED DESTINATION'), &
            'rejected submodule packet never materializes')
        call cleanup_tree(root)
    end subroutine test_multiple_interfaces

    subroutine test_action_result_warm_validation(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        type(action_result_store_t) :: result_store
        character(len=:), allocatable :: warm_key, disk_blob
        type(action_result_store_t) :: disk_store
        integer :: tier
        type(immutable_tree_entry_t), allocatable :: entries(:)
        character(len=:), allocatable :: root, object_file, blob_path
        character(len=HASH_LEN) :: result_id
        integer :: ierr, cleanup, epoch_before, epoch_after
        logical :: restored

        root = temp_root('action-result-warm')
        call cleanup_tree(root)
        call make_dir(root)
        object_file = root//'/object.o'
        call write_file(object_file, 'WARM OBJECT BYTES')
        call cache_init(c, root//'/cache')
        call cache_store_action(c, 'warm-result', object_file, root,&
            [character(len=1) ::], &
            result_id, ierr)
        call test_assert(suite, ierr == 0, 'publish the warm action result')
        ! The tier that holds the result (RAM first) and its key there.
        call tiered_read_store(root//'/cache/store/v2', 'warm-result', .false., &
            result_store, tier, ierr)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, &
            'warm action result store opens')
        warm_key = tiered_key(root//'/cache/store/v2', result_store, 'warm-result')
        call action_result_preview(result_store, warm_key, entries, &
            result_id, ierr)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, &
            'warm result manifest validates')
        if (.not. allocated(entries)) then
            call test_assert(suite, .false., &
                'warm result manifest contains its output entry')
            call cleanup_tree(root)
            return
        end if
        if (size(entries) == 0) then
            call test_assert(suite, .false., &
                'warm result manifest contains its output entry')
            call cleanup_tree(root)
            return
        end if
        blob_path = immutable_store_blob_path(result_store%objects, &
            entries(1)%object_id)

        epoch_before = read_lease_epoch(result_store%root_dir)
        call test_assert(suite, epoch_before < 0, &
            'action publication writes no shared lease metadata')
        call cache_restore_action(c, 'warm-result', object_file, root, restored)
        call test_assert(suite, restored, &
            'matching local object validates against the action result')
        call test_assert(suite, file_has_bytes(object_file, 'WARM OBJECT BYTES'), &
            'warm validation preserves the actual local object')
        epoch_after = read_lease_epoch(result_store%root_dir)
        call test_assert(suite, epoch_after < 0, &
            'warm local validation writes no shared lease metadata')

        ! The restore above proved reuse and queued the result for the disk.
        call tiered_flush()
        call action_result_store_init(disk_store, root//'/cache/store/v2', ierr)
        disk_blob = immutable_store_blob_path(disk_store%objects, entries(1)%object_id)
        call corrupt(suite, blob_path)
        call write_file(object_file, 'DIFFERENT LOCAL OBJECT')
        call cache_restore_action(c, 'warm-result', object_file, root, restored)
        call test_assert(suite, restored .and. &
            file_has_bytes(object_file, 'WARM OBJECT BYTES'), &
            'a corrupt RAM copy falls back to the intact disk copy')
        ! With every copy corrupt no tier may produce a hit.
        call corrupt(suite, blob_path)
        if (disk_blob /= blob_path) call corrupt(suite, disk_blob)
        call action_result_manifest_preview(result_store, warm_key, entries, &
            result_id, ierr)
        call test_assert_equal_int(suite, ACTION_RESULT_OK, ierr, &
            'manifest-only preview does not accept or inspect payload bytes')
        call action_result_preview(result_store, warm_key, entries, &
            result_id, ierr)
        call test_assert_equal_int(suite, ACTION_RESULT_CORRUPT, ierr, &
            'validated preview rejects a corrupt payload graph')
        call test_assert_equal_str(suite, '', trim(result_id), &
            'validated corrupt preview exposes no reusable result identity')
        call test_assert(suite, .not. allocated(entries), &
            'validated corrupt preview exposes no reusable entries')
        call cache_restore_action(c, 'warm-result', object_file, root, restored)
        call test_assert(suite, .not. restored, &
            'corrupt immutable object cannot produce a warm result hit')
        call test_assert(suite, file_has_bytes(object_file, 'WARM OBJECT BYTES'), &
            'corrupt immutable object does not replace the local output')
        call write_file(object_file, 'DIFFERENT LOCAL OBJECT')
        call cache_restore_action(c, 'warm-result', object_file, root, restored)
        call test_assert(suite, .not. restored, &
            'local mismatch still rejects a corrupt graph during restore')
        call test_assert(suite, file_has_bytes(object_file, 'DIFFERENT LOCAL OBJECT'), &
            'rejected corrupt graph preserves the mismatching local output')
        call write_file(object_file, 'WARM OBJECT BYTES')

        cleanup = fx_test_remove_tree(blob_path)
        call test_assert(suite, cleanup == 0, 'test removes the immutable object')
        if (disk_blob /= blob_path) cleanup = fx_test_remove_tree(disk_blob)
        call cache_restore_action(c, 'warm-result', object_file, root, restored)
        call test_assert(suite, .not. restored, &
            'missing immutable object falls through without a warm hit')
        call test_assert(suite, file_has_bytes(object_file, 'WARM OBJECT BYTES'), &
            'missing immutable object leaves the local output intact')
        call cleanup_tree(root)
    end subroutine test_action_result_warm_validation

    subroutine corrupt(suite, path)
        type(test_suite_t), intent(inout) :: suite
        character(len=*), intent(in) :: path
        integer :: status

        status = fx_test_chmod(path, 420)
        call test_assert_equal_int(suite, 0, status, &
            'test makes the immutable payload writable for corruption')
        call write_file(path, 'CORRUPTED RESULT OBJECT')
        status = fx_test_chmod(path, 292)
        call test_assert_equal_int(suite, 0, status, &
            'test restores immutable payload permissions')
    end subroutine corrupt

    subroutine test_smod_requirement(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, obj_path, smod_path
        character(len=HASH_LEN) :: out_id
        integer :: ierr
        logical :: restored

        root = temp_root('smod-payload')
        call cleanup_tree(root)
        call make_dir(root)
        obj_path = root//'/child.o'
        smod_path = root//'/root@child.smod'
        call write_file(obj_path, 'CHILD-OBJECT')
        call write_file(smod_path, 'CHILD-INTERFACE')
        call cache_init(c, root//'/cache')
        call cache_store_action(c, 'smod-child', obj_path, root,&
            [character(len=1) ::], &
            out_id, ierr, ['root@child'])
        call test_assert(suite, ierr == 0, 'store child submodule without a mod')
        call cache_restore_action(c, 'smod-child', obj_path, root, restored, &
            required_smod_names=['ROOT@CHILD'])
        call test_assert(suite, restored, 'required submodule name is case insensitive')
        call cache_restore_action(c, 'smod-child', obj_path, root, restored, &
            required_smod_names=['other@child'])
        call test_assert(suite, .not. restored, &
            'required submodule must match the published result')
        call cleanup_tree(root)
    end subroutine test_smod_requirement

    subroutine test_smod_metadata_rejection(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, obj_path
        character(len=HASH_LEN) :: out_id
        integer :: ierr
        logical :: restored

        root = temp_root('smod-metadata')
        call cleanup_tree(root)
        call make_dir(root)
        obj_path = root//'/root.o'
        call write_file(obj_path, 'PARENT-OBJECT')
        call write_file(root//'/root.smod', 'STALE-LOCAL-INTERFACE')
        call cache_init(c, root//'/cache')
        call cache_store_action(c, 'object-only', obj_path, root,&
            [character(len=1) ::], out_id, ierr)
        call test_assert(suite, ierr == 0, 'existing object-only API still stores')
        call cache_restore_action(c, 'object-only', obj_path, root, restored, &
            required_smod_names=['root'])
        call test_assert(suite, .not. restored, &
            'stale local submodule cannot supply missing record metadata')
        call make_dir(root//'/input')
        call write_file(root//'/escaped.smod', 'ESCAPED-INTERFACE')
        call cache_store_action(c, 'escaped-smod', obj_path, root//'/input',&
            [character(len=1) ::], &
            out_id, ierr, ['../escaped'])
        call test_assert(suite, ierr /= 0, &
            'submodule stem cannot escape its compiler output directory')
        call cache_store_action(c, 'missing-smod', obj_path, root,&
            [character(len=1) ::], &
            out_id, ierr, ['missing'])
        call test_assert(suite, ierr /= 0, 'missing required store artifact fails')
        call test_assert(suite, .not. cache_lookup(c, 'missing-smod'), &
            'failed submodule store never publishes an action result')
        call cleanup_tree(root)
    end subroutine test_smod_metadata_rejection

    subroutine test_binary_fingerprint(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, bin_path, restored_path
        character(len=:), allocatable :: source_dir, prefix_path
        integer :: ierr, mode, component_length
        logical :: matches, restored

        root = temp_root('binary')
        call cleanup_tree(root)
        call make_dir(root)
        bin_path = root//'/prog'
        restored_path = root//'/restored-prog'
        call write_file(bin_path, 'BINARY-ONE')

        call cache_init(c, root//'/cache')
        call cache_store_binary(c, 'link-prog', bin_path, ierr)
        call test_assert(suite, ierr == 0, 'store binary fingerprint succeeds')

        call cache_restore_binary(c, 'link-prog', restored_path, restored)
        call test_assert(suite, restored, 'binary result restores its executable bytes')
        call test_assert(suite, files_equal(bin_path, restored_path), &
            'restored link output matches the independent producer bytes')

        call cache_binary_matches(c, 'link-prog', bin_path, matches)
        call test_assert(suite, matches, 'unchanged binary matches fingerprint')

        call write_file(bin_path, 'BINARY-TWO-LONGER-PAYLOAD')
        call cache_binary_matches(c, 'link-prog', bin_path, matches)
        call test_assert(suite, .not. matches, 'resized binary fails fingerprint')

        source_dir = root//'/long-source'
        do while (len(source_dir) < 490)
            component_length = max(1, min(64, 490 - len(source_dir) - 1))
            source_dir = source_dir//'/'//repeat('d', component_length)
        end do
        call make_dir(source_dir)
        bin_path = source_dir//'/'//repeat('p', 48)
        prefix_path = bin_path(:512)
        call write_file(prefix_path, 'WRONG TRUNCATED PREFIX')
        call write_file(bin_path, 'COMPLETE LONG-PATH PRODUCER')
        ierr = fx_test_chmod(prefix_path, 292)
        call test_assert(suite, ierr == 0, 'set truncated-prefix file read-only')
        ierr = fx_test_chmod(bin_path, 292)
        call test_assert(suite, ierr == 0, 'set long-path producer read-only')

        call cache_store_binary(c, 'link-long-path', bin_path, ierr)
        call test_assert(suite, ierr == 0, 'publish binary from its complete long path')
        restored_path = root//'/restored-long-path'
        call cache_restore_binary(c, 'link-long-path', restored_path, restored)
        call test_assert(suite, restored, 'restore long-path producer to a short path')
        call test_assert(suite, &
            file_has_bytes(restored_path, 'COMPLETE LONG-PATH PRODUCER'), &
            'restore producer bytes rather than the different truncated-prefix file')
        call action_result_file_mode(restored_path, mode, ierr)
        call test_assert(suite, ierr == ACTION_RESULT_OK, &
            'restored long-path output has readable native permissions')
        call test_assert_equal_int(suite, mode, 292, &
            'restored output preserves independently assigned read-only permissions')
        call cache_binary_matches(c, 'link-long-path', bin_path, matches)
        call test_assert(suite, matches, &
            'receipt matches the complete long-path producer')
        call cache_binary_matches(c, 'link-long-path', prefix_path, matches)
        call test_assert(suite, .not. matches, &
            'different truncated-prefix bytes cannot satisfy the producer receipt')

        call cleanup_tree(root)
    end subroutine test_binary_fingerprint

    subroutine test_refused_ram_tier(suite)
        !! A RAM tier that opens but refuses the write (a full tmpfs such as a
        !! container's 64 MiB /dev/shm; here every blob prefix directory is a
        !! regular file) must leave the result to the disk store, not fail.
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, ram, bin_path, restored_path
        character(len=*), parameter :: hex = '0123456789abcdef'
        character(len=2) :: prefix
        integer :: ierr, i
        logical :: restored

        root = temp_root('refused-ram')
        call cleanup_tree(root)
        ram = root//'/ram'
        call make_dir(ram//'/blobs/sha256')
        do i = 0, 255
            prefix = hex(i/16 + 1:i/16 + 1)//hex(mod(i, 16) + 1:mod(i, 16) + 1)
            call write_file(ram//'/blobs/sha256/'//prefix, 'not a directory')
        end do
        call private_ram_tier(ram)
        bin_path = root//'/prog'
        restored_path = root//'/restored-prog'
        call write_file(bin_path, 'BINARY-REFUSED-BY-RAM')
        call cache_init(c, root//'/cache')
        call cache_store_binary(c, 'link-refused', bin_path, ierr)
        call test_assert(suite, ierr == 0, 'a refused RAM tier still stores the binary')
        call cache_restore_binary(c, 'link-refused', restored_path, restored)
        call test_assert(suite, restored .and. files_equal(bin_path, restored_path), &
            'the binary stored past a refused RAM tier restores')
        call private_ram_tier(temp_root('ram-tier'))
        call cleanup_tree(root)
    end subroutine test_refused_ram_tier

    subroutine test_v2_only(suite)
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: c
        character(len=:), allocatable :: root, object_file, destination
        character(len=HASH_LEN) :: output_id, restored_id
        integer :: ierr
        logical :: restored, v1_exists

        root = temp_root('v2-only')
        call cleanup_tree(root)
        call make_dir(root)
        object_file = root//'/source.o'
        destination = root//'/restored.o'
        call write_file(object_file, 'PERSISTENT V2 OBJECT')
        call cache_init(c, root//'/cache')
        call cache_store_action(c, 'v2-action', object_file, root,&
            [character(len=1) ::], &
            output_id, ierr)
        call test_assert(suite, ierr == 0, 'v2 action publication succeeds')
        inquire (file=root//'/cache/store/v1', exist=v1_exists)
        call test_assert(suite, .not. v1_exists, &
            'compile publication creates no v1 store')
        call cache_init(c, root//'/cache')
        call test_assert(suite, cache_lookup(c, 'v2-action'), &
            'reopened v2 action remains available without v1')
        call cache_restore_action(c, 'v2-action', destination, root, restored, &
            restored_id)
        call test_assert(suite, restored, 'v2 object restores')
        call test_assert_equal_str(suite, trim(output_id), trim(restored_id), &
            'restored complete packet preserves its canonical identity')
        call test_assert(suite, file_has_bytes(destination, 'PERSISTENT V2 OBJECT'), &
            'v2 restore yields original object bytes')
        call cleanup_tree(root)
    end subroutine test_v2_only

    function temp_root(tag) result(path)
        character(len=*), intent(in) :: tag
        character(len=:), allocatable :: path
        integer, save :: counter = 0
        character(len=32) :: counter_text
        character(len=512) :: tmpdir
        integer :: status

        counter = counter + 1
        write (counter_text, '(I0)') counter
        call get_environment_variable('TMPDIR', tmpdir, status=status)
        if (status /= 0 .or. len_trim(tmpdir) == 0) tmpdir = '/var/tmp'
        path = trim(tmpdir)//'/fx action;$(fixture)-'//trim(tag)//'-'// &
            trim(counter_text)
    end function temp_root

    subroutine make_dir(path)
        character(len=*), intent(in) :: path
        integer :: ierr

        ierr = fx_test_mkdir_p(path)
        if (ierr /= 0) error stop 'fixture directory creation failed'
    end subroutine make_dir

    subroutine cleanup_tree(path)
        character(len=*), intent(in) :: path

        call remove_tree(path)
    end subroutine cleanup_tree

    subroutine remove_tree(path)
        character(len=*), intent(in) :: path
        integer :: ierr

        ierr = fx_test_remove_tree(path)
        if (ierr /= 0) error stop 'fixture tree removal failed'
    end subroutine remove_tree

    subroutine write_file(path, content)
        character(len=*), intent(in) :: path, content
        integer :: u

        open (newunit=u, file=trim(path), status='replace', access='stream', &
            form='unformatted')
        write (u) content
        close (u)
    end subroutine write_file

    integer function read_lease_epoch(store_root) result(epoch)
        character(len=*), intent(in) :: store_root
        character(len=128) :: header
        integer :: unit, ios, separator

        epoch = -1
        open(newunit=unit, file=trim(store_root)//'/.fx-metadata/leases', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read(unit, '(A)', iostat=ios) header
        close(unit)
        if (ios /= 0) return
        separator = index(header, '|')
        if (separator <= 0) return
        read(header(separator + 1:), *, iostat=ios) epoch
        if (ios /= 0) epoch = -1
    end function read_lease_epoch

    subroutine delete_file(path)
        character(len=*), intent(in) :: path
        integer :: u, ios

        open (newunit=u, file=trim(path), status='old', iostat=ios)
        if (ios == 0) close (u, status='delete')
    end subroutine delete_file

    logical function file_has_bytes(path, expected) result(equal)
        character(len=*), intent(in) :: path, expected
        character(len=:), allocatable :: actual
        integer :: u, ios, file_size
        logical :: exists

        equal = .false.
        inquire (file=trim(path), exist=exists)
        if (.not. exists) return
        inquire (file=trim(path), size=file_size)
        if (file_size /= len(expected)) return
        allocate (character(len=file_size) :: actual)
        open (newunit=u, file=trim(path), status='old', access='stream', &
            form='unformatted', iostat=ios)
        if (ios /= 0) return
        read (u, iostat=ios) actual
        close (u)
        if (ios /= 0) return
        equal = actual == expected
    end function file_has_bytes

    logical function files_equal(a, b) result(equal)
        character(len=*), intent(in) :: a, b
        integer :: sa, sb, ua, ub, ios
        character(len=1) :: ca, cb

        equal = .false.
        inquire (file=trim(a), size=sa)
        inquire (file=trim(b), size=sb)
        if (sa /= sb .or. sa <= 0) return
        open (newunit=ua, file=trim(a), access='stream', form='unformatted', &
            status='old')
        open (newunit=ub, file=trim(b), access='stream', form='unformatted', &
            status='old')
        equal = .true.
        do
            read (ua, iostat=ios) ca
            if (ios /= 0) exit
            read (ub, iostat=ios) cb
            if (ios /= 0 .or. ca /= cb) then
                equal = .false.
                exit
            end if
        end do
        close (ua)
        close (ub)
    end function files_equal

    subroutine test_include_search_dirs(suite)
        !! The compiler independently selects headers; cache receipts must follow it.
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: cache
        character(:), allocatable :: root, source, executable, restored
        character(len=512) :: directories(2), swapped(2)
        character(len=HASH_LEN) :: initial, warm, changed, cpp_key, dep_keys(0)
        integer :: ierr
        logical :: hit
        character(len=1), parameter :: nl = new_line('a')

        root = temp_root('include-search')
        call cleanup_tree(root)
        call make_dir(root//'/src')
        call make_dir(root//'/first')
        call make_dir(root//'/second')
        directories = [character(len=512) :: root//'/first', root//'/second']
        source = root//'/src/main.f90'
        executable = root//'/reference'
        restored = root//'/restored'
        call write_file(source, "program p"//nl//"include 'value.inc'"//nl// &
            'end program p'//nl)
        call write_file(root//'/first/value.inc', "include 'nested.inc'"//nl)
        call write_file(root//'/first/nested.inc', "print '(i0)', 11"//nl)
        call write_file(root//'/second/value.inc', "print '(i0)', 99"//nl)
        call reference_include_program(suite, source, directories, executable, '11')
        call cache_init(cache, root//'/cache')
        initial = cache_key_for(source, 'reference-compiler', '-cpp', dep_keys, 0, &
            include_dirs=directories)
        call cache_store_binary(cache, initial, executable, ierr)
        call test_assert_equal_int(suite, 0, ierr, 'stores compiled include behavior')

        call write_file(root//'/second/value.inc', "print '(i0)', 77"//nl)
        warm = cache_key_for(source, 'reference-compiler', '-cpp', dep_keys, 0, &
            include_dirs=directories)
        call cache_restore_binary(cache, warm, restored, hit)
        call test_assert(suite, hit, 'editing unselected include retains warm receipt')
        call assert_program_output(suite, restored, '11')

        call write_file(root//'/first/nested.inc', "print '(i0)', 22"//nl)
        changed = cache_key_for(source, 'reference-compiler', '-cpp', dep_keys, 0, &
            include_dirs=directories)
        call cache_restore_binary(cache, changed, restored, hit)
        call test_assert(suite, .not. hit, &
            'recursive selected include invalidates receipt')
        call reference_include_program(suite, source, directories, executable, '22')
        call cache_store_binary(cache, changed, executable, ierr)
        call test_assert_equal_int(suite, 0, ierr, 'stores updated include behavior')
        call cache_restore_binary(cache, changed, restored, hit)
        call test_assert(suite, hit, 'updated include result restores')
        call assert_program_output(suite, restored, '22')

        swapped = directories(2:1:-1)
        changed = cache_key_for(source, 'reference-compiler', '-cpp', dep_keys, 0, &
            include_dirs=swapped)
        call cache_restore_binary(cache, changed, restored, hit)
        call test_assert(suite, .not. hit, 'include search order changes receipt')
        call reference_include_program(suite, source, swapped, executable, '77')
        call write_file(source, 'program p'//nl//'#include "value.inc"'//nl// &
            'end program p'//nl)
        cpp_key = cache_key_for(source, 'reference-compiler', '-cpp', dep_keys, 0, &
            include_dirs=directories)
        call reference_include_program(suite, source, directories, executable, '22')
        call cache_store_binary(cache, cpp_key, executable, ierr)
        call write_file(root//'/first/nested.inc', "print '(i0)', 33"//nl)
        changed = cache_key_for(source, 'reference-compiler', '-cpp', dep_keys, 0, &
            include_dirs=directories)
        call cache_restore_binary(cache, changed, restored, hit)
        call test_assert(suite, .not. hit, 'quoted CPP include invalidates receipt')
        call reference_include_program(suite, source, directories, executable, '33')
        call cleanup_tree(root)
    end subroutine test_include_search_dirs

    subroutine test_key_completeness(suite)
        !! Keys cover every dependency key, full flag text and angle-bracket
        !! includes; an unkeyable include or an empty key never hits.
        type(test_suite_t), intent(inout) :: suite
        type(cache_t) :: cache
        character(:), allocatable :: root, source, executable, restored, flags
        character(len=512) :: directories(1)
        character(len=HASH_LEN) :: deps(200), key_a, key_b
        integer :: i, ierr
        logical :: hit
        character(len=1), parameter :: nl = new_line('a')

        root = temp_root('key-completeness')
        call cleanup_tree(root)
        call make_dir(root//'/src')
        call make_dir(root//'/inc')
        source = root//'/src/main.f90'
        executable = root//'/reference'
        restored = root//'/restored'
        directories(1) = root//'/inc'
        call write_file(source, 'program p'//nl//'#include <value.inc>'//nl// &
            'end program p'//nl)
        call write_file(root//'/src/value.inc', "print '(i0)', 5"//nl)
        call write_file(root//'/inc/value.inc', "print '(i0)', 6"//nl)

        do i = 1, size(deps)
            deps(i) = repeat('0', HASH_LEN - 3)//char(48 + mod(i, 10))//'00'
        end do
        key_a = cache_key_for(source, 'c', '-cpp', deps, size(deps), &
            include_dirs=directories)
        deps(150)(1:1) = 'f'
        key_b = cache_key_for(source, 'c', '-cpp', deps, size(deps), &
            include_dirs=directories)
        call test_assert(suite, len_trim(key_a) == HASH_LEN .and. key_a /= key_b, &
            'dependency key 150 of 200 changes the action key')

        flags = repeat('-O2 ', 150)
        key_a = cache_key_for(source, 'c', flags//'-DA', deps, 0, &
            include_dirs=directories)
        key_b = cache_key_for(source, 'c', flags//'-DB', deps, 0, &
            include_dirs=directories)
        call test_assert(suite, key_a /= key_b, 'flag text past 512 bytes is keyed')

        ! The compiler resolves <value.inc> in the include directory only.
        call reference_angle_program(suite, source, directories(1), executable, '6')
        key_a = cache_key_for(source, 'c', '-cpp', deps, 0, include_dirs=directories)
        call write_file(root//'/src/value.inc', "print '(i0)', 7"//nl)
        key_b = cache_key_for(source, 'c', '-cpp', deps, 0, include_dirs=directories)
        call test_assert(suite, key_a == key_b, &
            'angle include ignores the including directory')
        call write_file(root//'/inc/value.inc', "print '(i0)', 8"//nl)
        key_b = cache_key_for(source, 'c', '-cpp', deps, 0, include_dirs=directories)
        call test_assert(suite, key_a /= key_b, 'angle include content is keyed')

        call write_file(source, 'program p'//nl//'#include VALUE_FILE'//nl// &
            'end program p'//nl)
        key_a = cache_key_for(source, 'c', '-cpp', deps, 0, include_dirs=directories)
        call test_assert(suite, len_trim(key_a) == 0, &
            'macro include makes the action unkeyable')
        call cache_init(cache, root//'/cache')
        call cache_store_binary(cache, key_a, executable, ierr)
        call test_assert(suite, ierr /= 0, 'empty key is never stored')
        call cache_restore_binary(cache, key_a, restored, hit)
        call test_assert(suite, .not. hit, 'empty key never hits')
        call test_assert(suite, .not. cache_lookup(cache, key_a), &
            'empty key lookup misses')
        call cleanup_tree(root)
    end subroutine test_key_completeness

    subroutine reference_angle_program(suite, source, directory, executable, wanted)
        type(test_suite_t), intent(inout) :: suite
        character(len=*), intent(in) :: source, directory, executable, wanted
        character(len=512) :: arguments(6)
        type(proc_result_t) :: child

        arguments = [character(len=512) :: 'gfortran', '-cpp', &
            '-I'//trim(directory), source, '-o', executable]
        call proc_exec(arguments, size(arguments), child)
        call test_assert_equal_int(suite, 0, child%exit_code, &
            'reference compiler builds angle include program')
        call assert_program_output(suite, executable, wanted)
    end subroutine reference_angle_program

    subroutine reference_include_program(suite, source, directories, executable, wanted)
        type(test_suite_t), intent(inout) :: suite
        character(len=*), intent(in) :: source, directories(:), executable, wanted
        character(len=512) :: arguments(7)
        type(proc_result_t) :: child

        arguments = [character(len=512) :: 'gfortran', '-cpp', &
            '-I'//trim(directories(1)), '-I'//trim(directories(2)), &
            source, '-o', executable]
        call proc_exec(arguments, size(arguments), child)
        call test_assert_equal_int(suite, 0, child%exit_code, &
            'independent compiler builds include fixture')
        if (child%exit_code /= 0) then
            write (*, '(a)') child%stderr_text
            return
        end if
        call assert_program_output(suite, executable, wanted)
    end subroutine reference_include_program

    subroutine assert_program_output(suite, executable, wanted)
        type(test_suite_t), intent(inout) :: suite
        character(len=*), intent(in) :: executable, wanted
        type(proc_result_t) :: child

        call proc_exec([executable], 1, child)
        call test_assert_equal_int(suite, 0, child%exit_code, 'include program runs')
        call test_assert_equal_str(suite, wanted//new_line('a'), child%stdout_text, &
            'include-selected observable executable output')
    end subroutine assert_program_output

    subroutine test_file_hash_hook(suite)
        !! Installing a file-hash hook must route source keying through it, and
        !! clearing it must restore the default sha256 keying.
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: root, path
        character(len=HASH_LEN) :: h_default, h_hook, h_restored

        root = temp_root('hook')
        call make_dir(root)
        path = root//'/unit.f90'
        call write_file(path, 'program p; end program p')

        call cache_source_tree_hash(path, h_default)

        hook_calls = 0
        call cache_set_file_hash_hook(counting_hash)
        call cache_source_tree_hash(path, h_hook)
        call test_assert(suite, hook_calls > 0, 'installed hook is invoked')
        call test_assert(suite, h_hook /= h_default, &
            'hook changes the source-tree key')

        call cache_clear_file_hash_hook()
        call cache_source_tree_hash(path, h_restored)
        call test_assert(suite, h_restored == h_default, &
            'clearing the hook restores default keying')
    end subroutine test_file_hash_hook

    subroutine counting_hash(path, hex, ierr)
        character(len=*), intent(in) :: path
        character(len=64), intent(out) :: hex
        integer, intent(out) :: ierr

        hook_calls = hook_calls + 1
        hex = repeat('a', 64)
        if (len_trim(path) == 0) hex = repeat('b', 64)
        ierr = 0
    end subroutine counting_hash

end program test_action_cache
