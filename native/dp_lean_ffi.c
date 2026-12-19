#include <lean/lean.h>
#include <stdlib.h>
#include <string.h>
#include "dp_sys.h"

LEAN_EXPORT lean_obj_res dp_lean_sys_invoke(b_lean_obj_arg req, lean_obj_arg world) {
    (void)world;
    const char *cstr = lean_string_cstr(req);
    char *res = dp_sys_invoke_json(cstr ? cstr : "{}");
    lean_object *out = lean_mk_string(res ? res : "{\"ok\":false,\"error\":\"oom\"}");
    free(res);
    return lean_io_result_mk_ok(out);
}

LEAN_EXPORT lean_obj_res dp_lean_sys_alarm(uint32_t seconds, lean_obj_arg world) {
    (void)world;
    dp_sys_alarm(seconds);
    return lean_io_result_mk_ok(lean_box(0));
}

LEAN_EXPORT lean_obj_res dp_lean_sys_read_stdin_bounded(size_t max_bytes, lean_obj_arg world) {
    (void)world;
    size_t len = 0;
    int too_large = 0;
    char *buf = dp_sys_read_stdin_bounded(max_bytes, &len, &too_large);
    if (too_large) {
        return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string("Bridge request is too large.")));
    }
    if (!buf) {
        return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string("Could not read standard input.")));
    }
    lean_object *out = lean_mk_string_from_bytes(buf, len);
    free(buf);
    return lean_io_result_mk_ok(out);
}
