/* Native Windows implementation of the Fx system boundary. */
#include "fx_win32.h"
#include "fx_job_win32.h"
#include <io.h>
#include <fcntl.h>
#include <stdint.h>
#include <limits.h>
#include <stdio.h>
#include <string.h>
#include <ctype.h>
#include <time.h>
#include <sys/stat.h>

#define strncasecmp _strnicmp

wchar_t *fx_win32_utf16(const char *text)
{
    wchar_t *wide = fx_win32_wide(text);
    if (!wide) fx_win32_errno(GetLastError());
    return wide;
}

/* Quote every argument using the Microsoft C runtime's argv rules. The
 * caller supplies the complete packed byte extent so malformed input cannot
 * read into another object. CreateProcessW's limit includes the final NUL. */
wchar_t *fx_win32_command_line(const char *packed, int length, int count)
{
    wchar_t *line, *argument;
    const char *cursor = packed, *end, *zero;
    size_t used = 0, i, slashes, n;
    int index;
    if (!packed || length <= 0 || count <= 0) { errno = EINVAL; return NULL; }
    end = packed + length;
    line = malloc(32767 * sizeof(*line));
    if (!line) { errno = ENOMEM; return NULL; }
    for (index = 0; index < count; ++index) {
        zero = memchr(cursor, 0, (size_t)(end - cursor));
        if (!zero) { errno = EINVAL; goto failed; }
        argument = fx_win32_utf16(cursor);
        if (!argument) goto failed;
        n = wcslen(argument);
        if (used + 3 >= 32767) { free(argument); errno = E2BIG; goto failed; }
        if (index) line[used++] = L' ';
        line[used++] = L'"';
        for (i = 0; i < n;) {
            slashes = 0;
            while (i < n && argument[i] == L'\\') { ++slashes; ++i; }
            if (i == n || argument[i] == L'"') slashes *= 2;
            if (used + slashes + 3 >= 32767) {
                free(argument); errno = E2BIG; goto failed;
            }
            while (slashes > 0) { line[used++] = L'\\'; --slashes; }
            if (i < n) {
                if (argument[i] == L'"') line[used++] = L'\\';
                line[used++] = argument[i++];
            }
        }
        line[used++] = L'"';
        free(argument);
        cursor = zero + 1;
    }
    if (cursor != end) { errno = EINVAL; goto failed; }
    line[used] = 0;
    return line;
failed:
    free(line);
    return NULL;
}

static int fx_win32_spawn(const char *packed, int count, HANDLE out, HANDLE err,
                          PROCESS_INFORMATION *process, HANDLE *job)
{
    STARTUPINFOEXW startup;
    SIZE_T extent = 0;
    HANDLE inherited[3], input = INVALID_HANDLE_VALUE;
    JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits;
    SECURITY_ATTRIBUTES security = {sizeof(security), NULL, TRUE};
    wchar_t *command;
    const char *cursor = packed;
    size_t bytes = 0, n;
    DWORD failure;
    int i, rc = -1;
    if (!packed || count <= 0 || count > 32767) { errno = EINVAL; return -1; }
    for (i = 0; i < count; ++i) {
        n = strlen(cursor) + 1;
        if (n > INT_MAX - bytes) { errno = E2BIG; return -1; }
        bytes += n; cursor += n;
    }
    command = fx_win32_command_line(packed, (int)bytes, count);
    if (!command) return -1;
    memset(&startup, 0, sizeof(startup));
    memset(process, 0, sizeof(*process));
    startup.StartupInfo.cb = sizeof(startup);
    *job = CreateJobObjectW(NULL, NULL);
    if (!*job) goto failed;
    memset(&limits, 0, sizeof(limits));
    limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    if (!SetInformationJobObject(*job, JobObjectExtendedLimitInformation,
                                 &limits, sizeof(limits))) goto failed;
    if (!DuplicateHandle(GetCurrentProcess(), GetStdHandle(STD_INPUT_HANDLE),
                          GetCurrentProcess(), &input, 0, TRUE,
                          DUPLICATE_SAME_ACCESS))
        input = CreateFileW(L"NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE,
                            &security, OPEN_EXISTING, 0, NULL);
    if (input == INVALID_HANDLE_VALUE) goto failed;
    inherited[0] = input; inherited[1] = out; inherited[2] = err;
    InitializeProcThreadAttributeList(NULL, 2, 0, &extent);
    startup.lpAttributeList = malloc(extent);
    if (!startup.lpAttributeList) { SetLastError(ERROR_NOT_ENOUGH_MEMORY); goto failed; }
    if (!InitializeProcThreadAttributeList(startup.lpAttributeList, 2, 0, &extent))
        goto free_attributes;
    if (!UpdateProcThreadAttribute(startup.lpAttributeList, 0,
            PROC_THREAD_ATTRIBUTE_HANDLE_LIST, inherited,
            (out == err ? 2 : 3) * sizeof(HANDLE), NULL, NULL))
        goto delete_attributes;
    if (!UpdateProcThreadAttribute(startup.lpAttributeList, 0,
            PROC_THREAD_ATTRIBUTE_JOB_LIST, job, sizeof(*job), NULL, NULL))
        goto delete_attributes;
    startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
    startup.StartupInfo.hStdInput = input;
    startup.StartupInfo.hStdOutput = out;
    startup.StartupInfo.hStdError = err;
    if (CreateProcessW(NULL, command, NULL, NULL, TRUE,
            EXTENDED_STARTUPINFO_PRESENT, NULL, NULL, &startup.StartupInfo, process))
        rc = 0;
delete_attributes:
    failure = GetLastError();
    DeleteProcThreadAttributeList(startup.lpAttributeList);
    SetLastError(failure);
free_attributes:
    failure = GetLastError(); free(startup.lpAttributeList); SetLastError(failure);
failed:
    failure = GetLastError();
    if (input != INVALID_HANDLE_VALUE) CloseHandle(input);
    free(command);
    if (rc) {
        if (*job) CloseHandle(*job);
        *job = NULL;
        fx_win32_errno(failure);
        return failure == ERROR_FILE_NOT_FOUND || failure == ERROR_PATH_NOT_FOUND ? 127 : 126;
    }
    CloseHandle(process->hThread);
    process->hThread = NULL;
    return 0;
}

/* Both streams are drained even after a caller's buffer is full. */
int fx_c_exec(const char *packed, int count, char *out, int *out_len,
              char *err, int *err_len)
{
    SECURITY_ATTRIBUTES security = {sizeof(security), NULL, TRUE};
    PROCESS_INFORMATION process;
    HANDLE reads[2] = {NULL, NULL}, writes[2] = {NULL, NULL}, job = NULL;
    char *buffers[2] = {out, err}, discard[4096];
    int capacity[2] = {*out_len, *err_len}, used[2] = {0, 0}, done[2] = {0, 0};
    DWORD available, got, take, code = 0, waited;
    void *tracker = NULL;
    int i, progress, rc = -1, drained = 0, failure;
    *out_len = 0; *err_len = 0;
    if (capacity[0] < 0 || capacity[1] < 0) { errno = EINVAL; return -1; }
    for (i = 0; i < 2; ++i) {
        if (!CreatePipe(&reads[i], &writes[i], &security, 0) ||
            !SetHandleInformation(reads[i], HANDLE_FLAG_INHERIT, 0)) {
            fx_win32_errno(GetLastError()); goto cleanup;
        }
    }
    rc = fx_win32_spawn(packed, count, writes[0], writes[1], &process, &job);
    CloseHandle(writes[0]); writes[0] = NULL;
    CloseHandle(writes[1]); writes[1] = NULL;
    if (rc) goto cleanup;
    while (!done[0] || !done[1]) {
        failure = fx_win32_job_tree_poll(job, &tracker);
        if (failure) { errno = failure; rc = -1; break; }
        waited = WaitForSingleObject(process.hProcess, 0);
        if (waited == WAIT_FAILED) {
            fx_win32_errno(GetLastError()); rc = -1; break;
        }
        if (!drained && waited == WAIT_OBJECT_0) {
            if (!GetExitCodeProcess(process.hProcess, &code)) {
                fx_win32_errno(GetLastError()); rc = -1; break;
            }
            failure = fx_win32_job_tree_drain(job, &tracker, 5000);
            if (failure) { errno = failure; rc = -1; break; }
            drained = 1;
        }
        progress = 0;
        for (i = 0; i < 2; ++i) {
            if (done[i]) continue;
            if (!PeekNamedPipe(reads[i], NULL, 0, NULL, &available, NULL)) {
                if (GetLastError() != ERROR_BROKEN_PIPE) {
                    fx_win32_errno(GetLastError()); rc = -1;
                }
                done[i] = 1; continue;
            }
            if (!available) continue;
            take = (DWORD)(capacity[i] - used[i]);
            if (!take || take > sizeof(discard)) take = sizeof(discard);
            if (take > available) take = available;
            if (!ReadFile(reads[i], used[i] < capacity[i] ? buffers[i] + used[i] :
                    discard, take, &got, NULL)) {
                fx_win32_errno(GetLastError()); rc = -1; done[i] = 1; continue;
            }
            if (used[i] < capacity[i]) used[i] += (int)got;
            progress = 1;
        }
        if (rc) break;
        if (!progress) Sleep(1);
    }
    while (!rc && !drained) {
        failure = fx_win32_job_tree_poll(job, &tracker);
        if (failure) { errno = failure; rc = -1; break; }
        waited = WaitForSingleObject(process.hProcess, 1);
        if (waited == WAIT_FAILED) {
            fx_win32_errno(GetLastError()); rc = -1; break;
        }
        if (waited != WAIT_OBJECT_0) continue;
        if (!GetExitCodeProcess(process.hProcess, &code)) {
            fx_win32_errno(GetLastError()); rc = -1; break;
        }
        failure = fx_win32_job_tree_drain(job, &tracker, 5000);
        if (failure) { errno = failure; rc = -1; break; }
        drained = 1;
    }
    if (!rc) rc = (int)code;
    if (!drained) (void)fx_win32_job_tree_drain(job, &tracker, 5000);
    fx_win32_job_tree_free(&tracker);
    CloseHandle(process.hProcess);
    CloseHandle(job);
cleanup:
    for (i = 0; i < 2; ++i) {
        if (reads[i]) CloseHandle(reads[i]);
        if (writes[i]) CloseHandle(writes[i]);
    }
    *out_len = used[0]; *err_len = used[1];
    return rc;
}

int fx_c_exec_silent(const char *packed, int count)
{
    SECURITY_ATTRIBUTES security = {sizeof(security), NULL, TRUE};
    PROCESS_INFORMATION process;
    HANDLE job = NULL;
    HANDLE sink = CreateFileW(L"NUL", GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE,
                              &security, OPEN_EXISTING, 0, NULL);
    DWORD code, waited;
    void *tracker = NULL;
    int rc, failure;
    if (sink == INVALID_HANDLE_VALUE) return fx_win32_errno(GetLastError());
    rc = fx_win32_spawn(packed, count, sink, sink, &process, &job);
    CloseHandle(sink);
    if (rc) return rc;
    for (;;) {
        failure = fx_win32_job_tree_poll(job, &tracker);
        if (failure) { errno = failure; rc = -1; break; }
        waited = WaitForSingleObject(process.hProcess, 1);
        if (waited == WAIT_FAILED) {
            fx_win32_errno(GetLastError()); rc = -1; break;
        }
        if (waited != WAIT_OBJECT_0) continue;
        if (GetExitCodeProcess(process.hProcess, &code)) rc = (int)code;
        else { fx_win32_errno(GetLastError()); rc = -1; }
        break;
    }
    failure = fx_win32_job_tree_drain(job, &tracker, 5000);
    if (failure) { errno = failure; rc = -1; }
    fx_win32_job_tree_free(&tracker);
    CloseHandle(process.hProcess);
    CloseHandle(job);
    return rc;
}

int fx_c_kill(int pid, int signal_number)
{
    HANDLE process;
    DWORD access = signal_number ? PROCESS_TERMINATE : PROCESS_QUERY_LIMITED_INFORMATION;
    DWORD code;
    int rc;
    if (pid <= 0 || (signal_number != 0 && signal_number != 9 && signal_number != 15)) {
        errno = EINVAL; return -1;
    }
    process = OpenProcess(access, FALSE, (DWORD)pid);
    if (!process) return fx_win32_errno(GetLastError());
    if (!signal_number)
        rc = GetExitCodeProcess(process, &code) && code == STILL_ACTIVE ? 0 : -1;
    else rc = TerminateProcess(process, (UINT)(128 + signal_number)) ? 0 : -1;
    if (rc) fx_win32_errno(GetLastError());
    CloseHandle(process);
    return rc;
}

/* Fo's native Windows provider owns recursive event/reconciliation semantics.
 * This older fd-based Fx interface has no Windows implementation. */
int fx_c_inotify_init(void) { errno = ENOTSUP; return -1; }
int fx_c_inotify_add_watch(int fd, const char *path, int mask)
{ (void)fd; (void)path; (void)mask; errno = ENOTSUP; return -1; }
int fx_c_inotify_rm_watch(int fd, int wd)
{ (void)fd; (void)wd; errno = ENOTSUP; return -1; }
int fx_c_inotify_close(int fd) { (void)fd; errno = ENOTSUP; return -1; }
int fx_c_inotify_poll(int fd, char *path, int length, int *kind, int timeout)
{ (void)fd; (void)path; (void)length; (void)kind; (void)timeout; errno = ENOTSUP; return -1; }
