module fx_tiered_store
    !! RAM-first action store over the durable disk store, for build caches
    !! that must not wear the disk. New results go to a RAM tier (tmpfs). A
    !! result reaches the disk tier only when it is used again, so one-off
    !! results never touch the disk, and a disk hit is copied back into RAM.
    !! Both tiers are content addressed and verified on restore; losing the
    !! RAM tier (reboot) only costs recomputation of unproven results.
    !!
    !! One RAM store serves every disk store of the user, so fo, fortcache
    !! and Gremlin share a single bound. RAM keys are namespaced by the disk
    !! store and its epoch file, so each cache directory stays independent
    !! and deleting a disk store also retires its RAM entries. FX_CACHE_RAM=0 disables it,
    !! FX_CACHE_RAM_DIR places it (default /dev/shm/fx-cache-<uid>) and
    !! FX_CACHE_RAM_MAX_SIZE caps it (default 3/4 of tiered_ram_budget,
    !! never more than half the free tmpfs space).
    !! tmpfs holds only what is stored, so the cap is a ceiling, not a claim.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t, STD_ERR_EXISTS
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_info_t, file_info, file_remove, file_write_all, &
        folder_free_space, folder_list, name_rename, random_name, system_memory, &
        system_process_id, system_user_id, time_now, KIND_FILE
    use fx_immutable_manifest, only: immutable_tree_entry_t
    use fx_immutable_store, only: immutable_store_blob_path
    use fx_action_result_store, only: action_result_store_t, &
        action_result_store_init, action_result_lookup, &
        action_result_publish_files, action_result_action_key, &
        action_result_run_maintenance, ACTION_RESULT_OK, ACTION_RESULT_CONFLICT, &
        ACTION_RESULT_INVALID
    implicit none
    private

    integer, parameter, public :: TIER_NONE = 0, TIER_RAM = 1, TIER_DISK = 2

    public :: tiered_read_store, tiered_write_store, tiered_publish_files, tiered_ram_root, &
        tiered_ram_max_bytes, tiered_ram_budget, tiered_key, tiered_key_into, tiered_flush

    integer(int64), parameter :: SECOND = 1000000000_int64
    !! Reused results waiting for the disk: flushed in one batch once this
    !! many bytes of queue accumulate or the oldest entry is this old.
    integer(int64), parameter :: FLUSH_BYTES = 16384_int64
    integer(int64), parameter :: FLUSH_AGE = 300_int64
    !! Queues of processes that ended without flushing are dropped after this.
    integer(int64), parameter :: STALE_QUEUE_AGE = 86400_int64
    character(len=:), allocatable, save :: queue_token

contains

    subroutine tiered_ram_root(disk_root, ram_root)
        !! The shared RAM tier directory, or '' without a RAM tier.
        character(len=*), intent(in) :: disk_root
        character(len=:), allocatable, intent(out) :: ram_root
        character(len=4096) :: value
        integer :: length, status
        logical :: exists

        ram_root = ''
        call get_environment_variable('FX_CACHE_RAM', value, length, status)
        if (status == 0 .and. trim(value) == '0') return
        call get_environment_variable('FX_CACHE_RAM_DIR', value, length, status)
        if (status /= 0 .or. length == 0) then
            inquire (file='/dev/shm/.', exist=exists)
            if (.not. exists) return
            write (value, '(a,i0)') '/dev/shm/fx-cache-', system_user_id()
        end if
        ram_root = trim(value)
    end subroutine tiered_ram_root

    integer(int64) function tiered_ram_max_bytes(ram_root) result(cap)
        character(len=*), intent(in) :: ram_root
        integer(int64) :: free
        type(status_t) :: status
        logical :: explicit
        integer :: slash

        cap = ram_cap_setting(explicit)
        if (explicit) return
        slash = index(ram_root, '/', back=.true.)
        if (slash > 1) then
            call folder_free_space(ram_root(1:slash - 1), free, status)
            if (.not. status%ok()) call folder_free_space('/dev/shm', free, status)
            if (free > 0) cap = min(cap, free / 2_int64)
        end if
    end function tiered_ram_max_bytes

    integer(int64) function ram_cap_setting(explicit) result(cap)
        !! FX_CACHE_RAM_MAX_SIZE, else 3/4 of tiered_ram_budget.
        logical, intent(out) :: explicit
        character(len=64) :: text
        integer(int64) :: scale
        integer :: n, ios

        explicit = .false.
        call get_environment_variable('FX_CACHE_RAM_MAX_SIZE', text)
        n = len_trim(text)
        if (n > 0) then
            scale = 1
            select case (text(n:n))
            case ('K', 'k')
                scale = 1024_int64
            case ('M', 'm')
                scale = 1024_int64**2
            case ('G', 'g')
                scale = 1024_int64**3
            case ('T', 't')
                scale = 1024_int64**4
            end select
            if (scale > 1) n = n - 1
            read (text(1:n), *, iostat=ios) cap
            if (ios == 0 .and. cap > 0) then
                cap = cap * scale
                explicit = .true.
                return
            end if
        end if
        cap = tiered_ram_budget() / 4_int64 * 3_int64
    end function ram_cap_setting

    integer(int64) function tiered_ram_budget() result(budget)
        !! The user's RAM budget for all build caches: 1/12 of physical
        !! memory, at least 256M and at most 8G. The fx RAM tier takes 3/4,
        !! fo Gremlin's working trees the remaining 1/4.
        integer(int64) :: physical

        physical = system_memory()
        budget = min(8_int64 * 1024_int64**3, &
            max(256_int64 * 1024_int64**2, physical / 12_int64))
    end function tiered_ram_budget

    function tiered_key(disk_root, store, key) result(tier_key)
        !! The key to publish under in store: namespaced in the RAM tier.
        !! Concurrent callers use tiered_key_into (see its note).
        character(len=*), intent(in) :: disk_root, key
        type(action_result_store_t), intent(in) :: store
        character(len=:), allocatable :: tier_key

        call tiered_key_into(disk_root, store, key, tier_key)
    end function tiered_key

    subroutine tiered_key_into(disk_root, store, key, tier_key)
        !! tiered_key for code that runs in several threads at once: gfortran
        !! keeps the length of a deferred-length function result in a static
        !! of the caller, which concurrent calls share.
        character(len=*), intent(in) :: disk_root, key
        type(action_result_store_t), intent(in) :: store
        character(len=:), allocatable, intent(out) :: tier_key

        tier_key = key
        if (store%ram_tier) tier_key = ram_key(disk_root, key)
    end subroutine tiered_key_into

    function ram_key(disk_root, key) result(namespaced)
        character(len=*), intent(in) :: disk_root, key
        character(len=64) :: namespaced

        namespaced = sha256_string(trim(disk_root)//achar(0)//epoch(disk_root)// &
            achar(0)//trim(key))
    end function ram_key

    function epoch(disk_root) result(id)
        !! A per-disk-store token, created with the store; a new store (after
        !! deletion) gets a new one.
        character(len=*), intent(in) :: disk_root
        character(len=64) :: id

        id = read_or_create_epoch(disk_root)
    end function epoch

    function read_or_create_epoch(disk_root) result(id)
        !! The store's token. A new one is linked into place complete, so a
        !! concurrent reader never sees an empty or partial token.
        character(len=*), intent(in) :: disk_root
        character(len=64) :: id, fresh
        integer :: status, values(8)
        character(len=:), allocatable :: path

        path = trim(disk_root)//'/ram-epoch'
        id = read_token(path)
        if (len_trim(id) > 0) return
        call date_and_time(values=values)
        write (fresh, '(i0,8(1x,i0))') system_user_id(), values
        fresh = sha256_string(trim(fresh)//trim(disk_root))
        ! Whoever links first wins; everyone then reads the same complete token.
        call create_token(path, trim(fresh)//new_line('a'), status)
        id = read_token(path)
    end function read_or_create_epoch

    function read_token(path) result(id)
        character(len=*), intent(in) :: path
        character(len=64) :: id
        integer :: unit, ios

        id = ''
        open (newunit=unit, file=path, status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, '(a)', iostat=ios) id
        close (unit)
        if (ios /= 0) id = ''
    end function read_token



    subroutine tiered_write_store(disk_root, store, ierr, disk_max_bytes)
        !! Where a new result goes: the RAM tier, else the disk store. Publish
        !! under tiered_key(disk_root, store, key).
        character(len=*), intent(in) :: disk_root
        type(action_result_store_t), intent(out) :: store
        integer, intent(out) :: ierr
        integer(int64), intent(in), optional :: disk_max_bytes
        character(len=:), allocatable :: ram
        type(action_result_store_t) :: disk

        call tiered_ram_root(disk_root, ram)
        if (len(ram) > 0) then
            ! The disk store holds the epoch that namespaces RAM keys.
            call action_result_store_init(disk, disk_root, ierr)
            if (ierr /= 0) return
            call action_result_store_init(store, ram, ierr, &
                max_bytes=tiered_ram_max_bytes(ram))
            store%ram_tier = .true.
            if (ierr == 0) return
        end if
        if (present(disk_max_bytes)) then
            call action_result_store_init(store, disk_root, ierr, &
                max_bytes=disk_max_bytes)
        else
            call action_result_store_init(store, disk_root, ierr)
        end if
    end subroutine tiered_write_store

    subroutine tiered_publish_files(disk_root, store, key, sources, entries, &
            result_id, ierr)
        !! Publish under the tier key of store, from tiered_write_store. When
        !! the RAM tier cannot take the result (a full tmpfs, such as the
        !! 64 MiB /dev/shm of a container) the disk store takes it: a cache
        !! tier may cost speed, never the build.
        character(len=*), intent(in) :: disk_root, key, sources(:)
        type(action_result_store_t), intent(in) :: store
        type(immutable_tree_entry_t), intent(inout) :: entries(:)
        character(len=64), intent(out) :: result_id
        integer, intent(out) :: ierr
        type(immutable_tree_entry_t) :: original(size(entries))
        type(action_result_store_t) :: disk
        character(len=:), allocatable :: tier_key

        original = entries
        if (ram_has_room(disk_root, sources) .or. .not. store%ram_tier) then
            call tiered_key_into(disk_root, store, key, tier_key)
            call action_result_publish_files(store, tier_key, sources, entries, &
                result_id, ierr)
            if (.not. store%ram_tier .or. ierr == ACTION_RESULT_OK .or. &
                ierr == ACTION_RESULT_CONFLICT .or. ierr == ACTION_RESULT_INVALID) return
        end if
        entries = original
        call action_result_store_init(disk, disk_root, ierr)
        if (ierr /= 0) return
        call action_result_publish_files(disk, key, sources, entries, result_id, ierr)
    end subroutine tiered_publish_files

    logical function ram_has_room(disk_root, sources) result(room)
        !! The RAM tier takes a result only while min(half its filesystem,
        !! its configured cap) stays free afterwards: a build must not starve
        !! other users of /dev/shm (shared-memory IPC fails with SIGBUS on a
        !! full tmpfs), and eviction runs only after the work.
        character(len=*), intent(in) :: disk_root, sources(:)
        character(len=:), allocatable :: ram
        integer(int64) :: need, bytes
        integer(int64) :: free, total
        type(status_t) :: status
        integer :: i
        logical :: explicit

        room = .true.
        call tiered_ram_root(disk_root, ram)
        if (len(ram) == 0) return
        call folder_free_space(ram, free, status, total=total)
        if (.not. status%ok() .or. total <= 0) return
        need = 0
        do i = 1, size(sources)
            inquire (file=trim(sources(i)), size=bytes)
            if (bytes > 0) need = need + bytes
        end do
        room = free - need >= min(total / 2, ram_cap_setting(explicit))
    end function ram_has_room

    subroutine tiered_read_store(disk_root, key, use, store, tier, ierr, &
            disk_max_bytes)
        !! The tier holding key. With use=.true. (a restore, not a probe) a
        !! RAM hit is persisted to disk, proving reuse, and a disk hit is
        !! copied into RAM. Tier failures only reduce caching. Read store
        !! under tiered_key(disk_root, store, key).
        character(len=*), intent(in) :: disk_root, key
        logical, intent(in) :: use
        type(action_result_store_t), intent(out) :: store
        integer, intent(out) :: tier, ierr
        integer(int64), intent(in), optional :: disk_max_bytes
        type(action_result_store_t) :: ram, disk
        type(immutable_tree_entry_t), allocatable :: entries(:)
        character(len=64) :: result_id
        character(len=:), allocatable :: ram_root
        logical :: have_ram
        integer :: status

        tier = TIER_NONE
        call tiered_ram_root(disk_root, ram_root)
        have_ram = .false.
        if (len(ram_root) > 0) then
            call action_result_store_init(ram, ram_root, status, &
                max_bytes=tiered_ram_max_bytes(ram_root))
            ram%ram_tier = .true.
            have_ram = status == 0
        end if
        if (present(disk_max_bytes)) then
            call action_result_store_init(disk, disk_root, ierr, &
                max_bytes=disk_max_bytes)
        else
            call action_result_store_init(disk, disk_root, ierr)
        end if
        if (ierr /= 0 .and. .not. have_ram) return
        if (have_ram) then
            call action_result_lookup(ram, ram_key(disk_root, key), entries, &
                result_id, status)
            if (status == ACTION_RESULT_OK) then
                tier = TIER_RAM
                store = ram
                ierr = 0
                if (use) then
                    ! Reuse proves value: protect it in RAM and queue it for
                    ! the disk, which is written in batches, not per hit.
                    call mark_hot(ram, ram_key(disk_root, key))
                    call queue_persist(ram_root, disk_root, key)
                    call maybe_flush(ram_root)
                end if
                return
            end if
        end if
        if (.not. disk%initialized) return
        call action_result_lookup(disk, key, entries, result_id, status)
        store = disk
        ierr = 0
        if (status /= ACTION_RESULT_OK) return
        tier = TIER_DISK
        if (use .and. have_ram) then
            ! A cold hit becomes hot again: RAM serves the next use.
            call copy_result(disk, ram, ram_key(disk_root, key), entries)
            call mark_hot(ram, ram_key(disk_root, key))
        end if
    end subroutine tiered_read_store

    subroutine mark_hot(ram, key)
        !! Move a RAM record into the protected segment of the evictor.
        type(action_result_store_t), intent(in) :: ram
        character(len=*), intent(in) :: key
        character(len=64) :: id
        integer :: unit, ios

        id = action_result_action_key(key)
        open (newunit=unit, file=ram%root_dir//'/actions/sha256/'//id(1:2)//'/'// &
            id//'.hot', status='replace', action='write', iostat=ios)
        if (ios == 0) close (unit)
    end subroutine mark_hot

    subroutine own_queue(ram_root, path)
        !! This process's persist queue. Each process flushes only the results
        !! it queued, so no process writes into a store it did not use, and a
        !! process of another fx version never shares a queue with this one.
        character(len=*), intent(in) :: ram_root
        character(len=:), allocatable, intent(out) :: path
        integer(int64) :: clock
        character(len=48) :: token

        ! Compile threads queue concurrently; the first one names the queue.
        !$omp critical (fx_persist_queue)
        if (.not. allocated(queue_token)) then
            call system_clock(clock)
            write (token, '(i0,a,i0)') system_process_id(), '-', clock
            queue_token = trim(token)
        end if
        path = ram_root//'/.fx-persist-queue.'//queue_token
        !$omp end critical (fx_persist_queue)
    end subroutine own_queue

    subroutine queue_persist(ram_root, disk_root, key)
        character(len=*), intent(in) :: ram_root, disk_root, key
        character(len=:), allocatable :: queue
        integer :: unit, ios

        call own_queue(ram_root, queue)
        ! One appender at a time, so concurrent entries never overwrite.
        !$omp critical (fx_persist_append)
        open (newunit=unit, file=queue, position='append', action='write', iostat=ios)
        if (ios == 0) then
            write (unit, '(a)', iostat=ios) trim(disk_root)//achar(9)//trim(key)
            close (unit)
        end if
        !$omp end critical (fx_persist_append)
    end subroutine queue_persist

    subroutine maybe_flush(ram_root)
        character(len=*), intent(in) :: ram_root
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: queue

        call own_queue(ram_root, queue)
        call file_info(queue, info, status)
        if (.not. status%ok()) return
        if (info%size >= FLUSH_BYTES .or. time_now() - info%modified >= FLUSH_AGE * SECOND) &
            call tiered_flush()
    end subroutine maybe_flush

    subroutine tiered_flush()
        !! Run due store maintenance, then write every queued reused result to
        !! its disk store; one flush at a time per process.
        !$omp critical (fx_persist_flush)
        call flush_own_queue()
        !$omp end critical (fx_persist_flush)
    end subroutine tiered_flush

    subroutine flush_own_queue()
        !! Run due store maintenance, then write every queued reused result to
        !! its disk store in one batch. The queue is taken by rename, so
        !! concurrent flushers split it. Call at the end of a process.
        character(len=:), allocatable :: ram_root, queue
        character(len=4096) :: batch, line
        type(action_result_store_t) :: ram, disk
        type(immutable_tree_entry_t), allocatable :: entries(:), probe(:)
        character(len=64) :: result_id
        type(status_t) :: renamed
        integer :: unit, ios, tab, status
        logical :: store_exists

        ! Store evictions found due during the work run here, after it.
        call action_result_run_maintenance()
        call tiered_ram_root('', ram_root)
        if (len(ram_root) == 0) return
        call own_queue(ram_root, queue)
        call sweep_queues(ram_root, queue)
        batch = queue//'.batch'
        ! Appenders write either before this rename (into the batch read
        ! below) or after it (into a new queue), never into a file in flux.
        !$omp critical (fx_persist_append)
        call name_rename(queue, trim(batch), renamed)
        !$omp end critical (fx_persist_append)
        if (.not. renamed%ok()) return
        call action_result_store_init(ram, ram_root, status)
        if (status /= 0) return
        ram%ram_tier = .true.
        open (newunit=unit, file=trim(batch), status='old', action='read', iostat=ios)
        if (ios /= 0) return
        do
            read (unit, '(a)', iostat=ios) line
            if (ios /= 0) exit
            tab = index(line, achar(9))
            if (tab < 2) cycle
            ! A store deleted since the result was queued stays deleted: its
            ! RAM entries are retired with its epoch, and opening it would
            ! create it again in a directory its owner removed.
            inquire (file=line(1:tab - 1)//'/ram-epoch', exist=store_exists)
            if (.not. store_exists) cycle
            call action_result_store_init(disk, line(1:tab - 1), status)
            if (status /= 0) cycle
            call action_result_lookup(disk, trim(line(tab + 1:)), probe, result_id, &
                status)
            if (status == ACTION_RESULT_OK) cycle
            call action_result_lookup(ram, ram_key(line(1:tab - 1), &
                trim(line(tab + 1:))), entries, result_id, status)
            if (status /= ACTION_RESULT_OK) cycle
            call copy_result(ram, disk, trim(line(tab + 1:)), entries)
        end do
        close (unit)
        call file_remove(trim(batch), renamed)
    end subroutine flush_own_queue

    subroutine create_token(path, text, ierr)
        !! Creates path holding text unless it exists, so that a reader only
        !! ever sees a complete token. ierr is 0 when path exists afterwards.
        character(len=*), intent(in) :: path, text
        integer, intent(out) :: ierr
        character(len=:), allocatable :: staged
        type(status_t) :: status, removed

        ierr = 1
        call random_name(staged, status)
        if (.not. status%ok()) return
        staged = path//'.'//staged//'.tmp'
        call file_write_all(staged, text, status)
        if (.not. status%ok()) return
        call name_rename(staged, path, status, replace=.false.)
        if (.not. status%ok()) call file_remove(staged, removed)
        if (status%ok() .or. status%code == STD_ERR_EXISTS) ierr = 0
    end subroutine create_token

    subroutine sweep_queues(ram_root, own)
        !! Removes persist queues and batches in ram_root that nobody touched
        !! for STALE_QUEUE_AGE: their processes ended without flushing them. They
        !! are not written to disk, since their stores may be gone. own is kept.
        character(len=*), intent(in) :: ram_root, own
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: path
        integer, allocatable :: kinds(:)
        integer :: i

        call folder_list(ram_root, names, kinds, status)
        do i = 1, names%n
            if (index(names%items(i)%s, '.fx-persist-') /= 1) cycle
            path = ram_root//'/'//names%items(i)%s
            if (path == own .or. kinds(i) /= KIND_FILE) cycle
            call file_info(path, info, status, follow=.false.)
            if (.not. status%ok()) cycle
            if (time_now() - info%modified >= STALE_QUEUE_AGE * SECOND) &
                call file_remove(path, status)
        end do
    end subroutine sweep_queues

    subroutine copy_result(from, to, key, entries)
        type(action_result_store_t), intent(in) :: from, to
        character(len=*), intent(in) :: key
        type(immutable_tree_entry_t), intent(in) :: entries(:)
        type(immutable_tree_entry_t), allocatable :: copy(:)
        character(len=4096), allocatable :: sources(:)
        character(len=64) :: result_id
        integer :: i, status

        allocate (copy(size(entries)), sources(size(entries)))
        do i = 1, size(entries)
            copy(i) = entries(i)
            sources(i) = immutable_store_blob_path(from%objects, entries(i)%object_id)
        end do
        call action_result_publish_files(to, key, sources, copy, result_id, status)
    end subroutine copy_result

end module fx_tiered_store
