#ifndef DESKPILOT_SYS_H
#define DESKPILOT_SYS_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/// Executes one DeskPilot system capability request (UTF-8 JSON object with `"op"`)
/// and returns a newly `malloc`'d UTF-8 JSON reply string (caller must `free`).
char *dp_sys_invoke_json(const char *req_json);

/// Sets a POSIX alarm watchdog (used by `--host-serve` over forced SSH).
void dp_sys_alarm(uint32_t seconds);

/// Reads stdin up to `max_bytes`. Sets `*out_too_large = 1` if more than `max_bytes`
/// bytes are available on stdin. Caller must `free` the returned NUL-terminated buffer.
char *dp_sys_read_stdin_bounded(size_t max_bytes, size_t *out_len, int *out_too_large);

#ifdef __cplusplus
}
#endif

#endif
