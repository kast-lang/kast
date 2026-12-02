#include <Kast/io.h>
#include <Kast/sys.h>
#include <stdio.h>

String Kast_get_executable_path(void) {
#ifdef __POSIX__
    size_t buf_len = 1024;
    char* buf = Kast_allocate_raw(buf_len);
    int res = readlink("/proc/self/exe", buf, buf_len);
    if (res == -1) {
        exit_errno("failed to get executable path");
    }
    char* smaller_buf = Kast_allocate_raw(res);
    memcpy(smaller_buf, buf, res);
    String result = String_from_raw_parts(smaller_buf, res);
    Kast_free(buf);
    return result;
#else
    exit_with_error("get_executable_path is unsupported on current platform");
#endif
}

void Kast_chdir(StringView path) {
    char* path_c = StringView_to_C_String(path);
    int res = chdir(path_c);
    if (res == -1) {
        exit_errno("Kast_chdir");
    }
    Kast_free(path_c);
}

Int32 get_exit_code(int exit_status) {
#ifdef __POSIX__
    if (exit_status == -1) {
        exit_errno("exit status -1");
    }
    return WEXITSTATUS(exit_status);
#elif defined(_WIN32)
    if (exit_status == -1) {
        exit_errno("exit status -1");
    }
    return exit_status;
#else
    UNKOWN_SYSTEM
#endif
}

Int32 Kast_exec(StringView cmd) {
    char* cmd_c = StringView_to_C_String(cmd);
    int res = system(cmd_c);
    Kast_free(cmd_c);
    return get_exit_code(res);
}

void Kast_ExecResult_drop(Kast_ExecResult self) {
    String_drop(self.sout);
    String_drop(self.serr);
}

Kast_ExecResult Kast_exec_and_capture_output(StringView cmd) {
    char* cmd_c = StringView_to_C_String(cmd);
    FILE* p = popen(cmd_c, "r");
    if (p == NULL) {
        exit_errno("Failed to run %s", cmd_c);
    }
    Kast_free(cmd_c);
    String output = Kast_read_to_end(p);
    Int32 exit_code = get_exit_code(pclose(p));
    return (Kast_ExecResult) {
        .exit_code = exit_code,
        .sout = output,
        /* TODO implement stderr */
        .serr = String_from_C_StringView(""),
    };
}

bool Kast_getenv(StringView name, String* result) {
    char* name_c = StringView_to_C_String(name);
    char* buf = getenv(name_c);
    Kast_free(name_c);
    if (buf == NULL) {
        return false;
    } else {
        *result = String_from_C_StringView(buf);
        return true;
    }
}
